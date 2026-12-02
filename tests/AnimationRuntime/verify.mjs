import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import path from 'node:path';
import vm from 'node:vm';
import { pathToFileURL } from 'node:url';

// Execute the actual generated scripts with deterministic timers and a minimal DOM.
export async function verify(output) {
    const elements = new Map();
    const listeners = new Map();
    const timers = new Map();
    let timerId = 0;
    let writes = 0;
    const context = vm.createContext({
        document: {
            addEventListener: (event, callback) => listeners.set(event, callback),
            querySelector: () => null,
            getElementById(id) {
                if (!elements.has(id)) elements.set(id, {
                    style: {}, checked: false, attributes: {},
                    setAttribute(key, value) { this.attributes[key] = value; writes++; }
                });
                return elements.get(id);
            }
        },
        setTimeout(callback) { timers.set(++timerId, callback); return timerId; },
        clearTimeout: id => timers.delete(id)
    });
    const evaluate = source => vm.runInContext(source, context);
    const tick = () => {
        const pending = [...timers];
        for (const [id, callback] of pending) {
            if (timers.delete(id)) callback();
        }
    };
    const assets = path.join(output, 'contents_animation-runtime');
    for (const name of ['animationSeq', 'animationSeqReset', 'animationStart', 'animationReset', 'autoAnimation']) {
        evaluate(await readFile(path.join(assets, name + '.js'), 'utf8'));
    }
    const html = await readFile(path.join(output, 'animation-runtime.html'), 'utf8');
    for (const match of html.matchAll(/<script>([\s\S]*?)<\/script>/g)) evaluate(match[1]);

    assert.equal(timers.size, 0, 'no animation before DOM readiness');
    listeners.get('DOMContentLoaded')();
    assert.equal(timers.size, 1, 'initial page starts once');
    const firstFrame = elements.get('contentsID0').attributes.x1;
    tick();
    assert.notEqual(elements.get('contentsID0').attributes.x1, firstFrame);
    const pendingBeforeBoundary = [...timers.keys()];
    evaluate('drawPrev()');
    assert.deepEqual([...timers.keys()], pendingBeforeBoundary, 'first-page boundary keeps running');
    evaluate('drawNext()');
    assert.equal(timers.size, 0, 'leaving page stops its loop');
    const afterLeave = writes;
    tick();
    assert.equal(writes, afterLeave, 'hidden page no longer draws');
    evaluate('drawPrev()');
    assert.equal(timers.size, 1, 'backward navigation starts auto animation');
    assert.equal(elements.get('contentsID0').attributes.x1, firstFrame, 'revisit starts at frame zero');
    evaluate('drawNext(); drawNext(); drawNext(); drawNext()');
    assert.equal(timers.size, 1);
    const lastBoundary = [...timers.keys()];
    evaluate('drawNext()');
    assert.deepEqual([...timers.keys()], lastBoundary, 'last-page boundary keeps running');
    for (let i = 0; i < 20; i++) {
        const stale = [...timers.values()];
        evaluate('drawPrev()');
        assert.equal(timers.size, 0);
        const stoppedWrites = writes;
        stale.forEach(callback => callback());
        assert.equal(writes, stoppedWrites, 'cancelled callbacks cannot draw or reschedule');
        evaluate('drawNext()');
        assert.equal(timers.size, 1, '5 -> 4 -> 5 never duplicates the loop');
    }
    evaluate('drawPrev(); drawPrev(); animationStartMap.start1(); animationStartMap.start1()');
    assert.equal(timers.size, 1, 'repeated Start replaces the old sequence');
    const oldSequence = [...timers.values()];
    evaluate('animationResetMap.reset1()');
    assert.equal(timers.size, 0);
    const resetWrites = writes;
    oldSequence.forEach(callback => callback());
    for (let i = 0; i < 10; i++) tick();
    assert.equal(writes, resetWrites, 'Reset cancels sequential continuations');
    evaluate('animationStartMap.start1()');
    for (let i = 0; i < 3; i++) tick();
    assert.equal(elements.get('contentsID1').attributes.x1, 0, 'second sequence starts normally');
    for (let i = 0; i < 3; i++) tick();
    assert.equal(timers.size, 0, 'finite sequence completes');
    evaluate('animationStartMap.start1(); animationStartMap.start2()');
    assert.equal(timers.size, 2, 'different groups run independently');
    evaluate('animationStartMap.start2()');
    assert.equal(timers.size, 2, 'restarting a group preserves other groups');
    const staleSequences = [...timers.values()];
    evaluate('drawNext()');
    assert.equal(timers.size, 0, 'navigation cancels all old groups');
    const navigationWrites = writes;
    staleSequences.forEach(callback => callback());
    assert.equal(writes, navigationWrites, 'leaving mid-sequence prevents later stages');
    evaluate('animationStartMap.start2(); animationResetMap.reset2(); animationStartMap.start2()');
    assert.equal(timers.size, 1, 'manual loop can restart after Reset');
    evaluate('resetAll()');
    assert.equal(timers.size, 0);
    assert.equal(evaluate('animationRuns.size'), 0, 'stopped groups are released');
    return 'PASS: animation navigation, cancellation, sequences, group isolation and restart';
}

if (typeof process !== 'undefined' && process.argv[1] && import.meta.url === pathToFileURL(path.resolve(process.argv[1])).href) {
    console.log(await verify(process.argv[2]));
}
