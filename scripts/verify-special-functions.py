#!/usr/bin/env python3
"""Execute generated special functions and compare against independent formulas."""
import argparse
import math
from pathlib import Path
import subprocess


def hankel(order, x):
    previous = complex(math.sin(x), math.cos(x)) / x
    if order == 0:
        return previous
    current = previous / x + complex(-math.cos(x), math.sin(x)) / x
    for n in range(1, order):
        previous, current = current, (2 * n + 1) * current / x - previous
    return current


def expected_values(case):
    if case in ('hankel-scalar', 'hankel-array'):
        for order in range(6):
            for _ in range(2 if case == 'hankel-scalar' else 1):
                for x in (0.5, 1.0, 2.5, -1.25):
                    value = hankel(order, x)
                    yield value.real
                    yield value.imag
    else:
        raise ValueError('Unknown special-function case: ' + case)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('output_root', type=Path)
    parser.add_argument('case', choices=['hankel-scalar', 'hankel-array'])
    args = parser.parse_args()
    for language, command in (
        ('c', ['bash', 'proc_smoke_C.sh']),
        ('fortran', ['./checked.exe']),
        ('python', ['python3', 'smoke.py']),
    ):
        directory = args.output_root.resolve() / ('special-' + args.case + '-' + language)
        if language == 'fortran':
            subprocess.run(['gfortran', '-ffree-line-length-none', '-fcheck=all',
                            'smoke.f90', '-o', 'checked.exe'], cwd=directory,
                           timeout=60, check=True)
        completed = subprocess.run(command, cwd=directory, text=True, capture_output=True,
                                   timeout=60, check=True)
        actual = [float(value) for value in completed.stdout.split()]
        expected = list(expected_values(args.case))
        if len(actual) != len(expected):
            raise AssertionError(f'{language}: expected {len(expected)} values, got {len(actual)}')
        for index, (value, reference) in enumerate(zip(actual, expected)):
            if not math.isclose(value, reference, rel_tol=1e-11, abs_tol=1e-11):
                raise AssertionError(f'{language} value {index}: {value} != {reference}')
        print(f'{language} {args.case}: {len(actual)} values passed', flush=True)


if __name__ == '__main__':
    main()
