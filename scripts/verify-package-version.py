#!/usr/bin/env python3
"""Check that installation examples and package tests use the project version."""
from pathlib import Path
import re
import sys
import xml.etree.ElementTree as ET


def check(root):
    version = ET.parse(root / 'Aqualis.fsproj').findtext('./PropertyGroup/Version')
    paths = [root / 'README.md', root / 'docs/doc-en.md', root / 'docs/doc-jp.md',
             root / 'tests/Aqualis.PackageSmoke/README.md', *sorted((root / 'sample').glob('*.fsx'))]
    pattern = re.compile(
        r'(?:nuget:\s*Aqualis,\s*|Aqualis\s+|Aqualis\.|--version\s+|Add version\s+`)'
        r'(\d+\.\d+\.\d+)')
    references = []
    for path in paths:
        references.extend((path, match.group(1)) for match in pattern.finditer(path.read_text(encoding='utf-8-sig')))
    package = root / 'tests/Aqualis.PackageSmoke/Aqualis.PackageSmoke.fsproj'
    references.append((package, ET.parse(package).find('./ItemGroup/PackageReference[@Include="Aqualis"]').get('Version')))
    for relative, pattern in (
        ('tests/Aqualis.PackageSmoke/Program.fs', r'let expectedVersion = "([^"]+)"'),
        ('tests/Aqualis.Tests/GenerationContextTests.fs', r'Assert.Equal\("([^"]+)", Aqualis.Version\)'),
    ):
        path = root / relative
        references.append((path, re.search(pattern, path.read_text(encoding='utf-8-sig')).group(1)))
    errors = [f'{path.relative_to(root)}: {actual} != {version}'
              for path, actual in references if actual != version]
    return version, len(references), errors


if __name__ == '__main__':
    version, count, errors = check(Path(__file__).resolve().parent.parent)
    if errors:
        sys.exit('\n'.join(errors))
    print(f'Aqualis {version}: {count} package version references agree.')
