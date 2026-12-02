# Aqualis automated tests

The generated-code CI workflow runs the unit tests, local NuGet package smoke
test, animation lifecycle checks, generated-code runtime checks, and strict PHP
compatibility checks using the runner's installed PHP. Both CI workflows check
package version references, and publishing also requires the local package smoke
test. Testing additional PHP versions remains available through the commands below.

Run the regression test suite from the repository root:

```powershell
dotnet test
```

The generated-code runtime test runs in CI on Linux. It generates fresh C99,
Fortran, Python, JavaScript, and PHP programs from the current Aqualis build,
then compiles or executes them with their real runtimes. It adapts the text and
binary file round trips in `test/test5/test5.fsx` and the array operations in
`test/test0/test0.fsx`. It also checks C debug-array failures and exercises PHP
uploads through a local HTTP server, including rejection of public, symlinked,
and overly permissive destinations. The core Python program runs with NumPy
but without SciPy; a separate program checks the conditional SciPy import.

On Linux, install Bash, GCC, GNU Fortran, BLAS, LAPACK, and FFTW development
libraries, Python with NumPy and SciPy, Node.js, PHP CLI, and curl, then run
from the repository root:

```bash
dotnet run --project tests/Aqualis.GeneratedCodeSmoke/Aqualis.GeneratedCodeSmoke.fsproj -- /tmp/aqualis-generated
bash scripts/verify-generated-code.sh /tmp/aqualis-generated
```

On Windows with these runtimes installed in WSL, generate the programs with
Windows .NET first, then execute the verification script in WSL. For example,
from the repository root in PowerShell:

```powershell
dotnet run --project tests/Aqualis.GeneratedCodeSmoke/Aqualis.GeneratedCodeSmoke.fsproj --configuration Release -- .runtime-smoke
wsl --exec bash -lc 'cd /mnt/c/home/LightwaveLaboratory/Aqualis && bash scripts/verify-generated-code.sh /mnt/c/home/LightwaveLaboratory/Aqualis/.runtime-smoke'
```

Adjust the WSL path if the repository is elsewhere. The script uses WSL's
`node` when available, or Windows `node.exe` through WSL as a fallback. Generated
programs and their runtime files remain in the chosen output directory for
inspection; use a dedicated directory rather than one containing other data.

The existing `test` directory remains available for samples and manual
verification. Automated assertions belong under `tests/`.

## Special-function runtime regression

The main generated-code verifier also checks the spherical Hankel APIs against
analytic formulas and Legendre arrays against closed polynomial formulas.
It checks C array accesses in debug mode and enables Fortran runtime bounds checks.
To generate only these fixtures, run:

```powershell
dotnet run --project tests/Aqualis.GeneratedCodeSmoke/Aqualis.GeneratedCodeSmoke.fsproj -- artifacts/special-functions special-functions
```

Then run the following on Linux or WSL, using the Linux path to the output:

```bash
python3 scripts/verify-special-functions.py artifacts/special-functions hankel-scalar
python3 scripts/verify-special-functions.py artifacts/special-functions hankel-array
python3 scripts/verify-special-functions.py artifacts/special-functions legendre
```

## Animation lifecycle regression

With .NET 10 and Node.js installed, run these commands from the repository root:

```powershell
dotnet build Aqualis.fsproj
dotnet fsi tests/AnimationRuntime/generate.fsx .animation-runtime
node tests/AnimationRuntime/verify.mjs .animation-runtime
```

This executes the generated JavaScript with a minimal DOM and deterministic
timers. It checks initial playback, repeated page navigation, cancellation of
pending callbacks and sequential continuations, independent animation groups,
Start/Reset behavior, and navigation at the first and last pages. Use a dedicated
output directory for the generated HTML and assets.

## PHP version compatibility

Generate the current smoke programs, then run the PHP-only checks on Linux
(or WSL) with each PHP CLI executable:

```bash
dotnet run --project tests/Aqualis.GeneratedCodeSmoke/Aqualis.GeneratedCodeSmoke.fsproj --configuration Release -- /tmp/aqualis-generated
python3 scripts/verify-php-compatibility.py /tmp/aqualis-generated --php /path/to/php
```

The checks require Python 3, Bash, curl, and PHP with JSON, PCRE, session,
filter, and fileinfo support. They lint all generated PHP files, check numeric,
array, control-flow and text results against expected values, and run the
existing JSON schema and HTTP upload integration checks. PHP runs without
`php.ini`, with all error levels enabled; warnings, notices and deprecations
fail verification, including those logged by the HTTP server. Required shared
extensions are loaded explicitly when they are absent under `php -n`. Expected
Aqualis exceptions in the five invalid-input cases are checked separately.
Use ordinary Python execution, without `-O`, because the verifier uses assertions.

See [PHP compatibility results](../docs/php-compatibility.md) for the tested
versions and scope. Generated fixtures are modified by the JSON tests; use a
dedicated output directory and run versions sequentially.
