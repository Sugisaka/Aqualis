# Local NuGet package smoke test

Run `python3 scripts/verify-package-version.py` from the repository root to
check version references in the installation instructions, samples, and package tests.

Place `Aqualis.188.1.5.nupkg` in the repository's `artifacts` directory. From the repository root, run:

```powershell
dotnet restore tests/Aqualis.PackageSmoke/Aqualis.PackageSmoke.fsproj --configfile tests/Aqualis.PackageSmoke/NuGet.Config
dotnet run --project tests/Aqualis.PackageSmoke/Aqualis.PackageSmoke.fsproj --no-restore
```

`NuGet.Config` maps the `Aqualis` package to `artifacts` and other dependencies to nuget.org. This project uses a `PackageReference`, not a reference to the repository's `Aqualis.fsproj`. It is intentionally separate from `Aqualis.slnx`, so routine solution builds do not require a locally built package.

The smoke test checks the package version, generates Python, and exercises fixed-coordinate SVG, translated groups, pixel grids, fractional dimensions, numeric paths, connected arcs and lines with close, and 3D projections including circles in the XY, YZ, and ZX planes from the packaged assembly.

The project keeps its NuGet cache under `obj/packages`. If you rebuild the package without changing its version, remove that project-local cache before restoring again; NuGet otherwise reuses the previously installed package.
