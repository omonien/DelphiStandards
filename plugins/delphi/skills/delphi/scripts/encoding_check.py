#!/usr/bin/env python3
"""
encoding_check.py - Check and optionally fix Delphi source file encoding.

Rules enforced:
  .pas                          — must have UTF-8 BOM (EF BB BF) AND CRLF line endings
  .dpr, .dpk                    — CRLF; UTF-8 BOM required as soon as the file contains a
                                  non-ASCII byte (the IDE writes pure-ASCII ones without BOM)
  .dfm, .fmx, .dproj, .groupproj — must have CRLF line endings (no BOM requirement)

  .dfm, .fmx                    — additionally no raw non-ASCII bytes (reported, not fixed);
                                  binary form files are skipped untouched

--fix never changes the encoding. It adds a BOM only to files that are valid UTF-8; a
legacy ANSI file gets its line endings converted, is reported, and still needs a manual
conversion — a BOM in front of ANSI bytes would declare an encoding the file does not have.

When scanning a directory, repositories nested below it (git submodules such as
libs/DUnitX) are skipped: they are external code. Pointing the tool at a path inside
such a repository checks it like any other.

Usage:
  python encoding_check.py <dir>              # Check all files recursively
  python encoding_check.py <dir> --fix        # Fix all issues automatically
  python encoding_check.py <file.pas>         # Check a single file
  python encoding_check.py <file.pas> --fix   # Fix a single file
  python encoding_check.py src/ --summary     # Show totals only

Exit codes:
  0  All files OK (or all issues fixed when --fix is used)
  1  Issues found and not fixed (run --fix, or convert by hand what --fix cannot)
"""

import sys
import os
import re
import argparse
from pathlib import Path
from typing import NamedTuple

UTF8_BOM = b'\xef\xbb\xbf'

# Extensions that require UTF-8 BOM
BOM_EXTENSIONS = frozenset({'.pas', '.dpr', '.dpk'})

# Project sources the IDE itself writes without BOM while they are pure ASCII
BOM_ONLY_IF_NON_ASCII = frozenset({'.dpr', '.dpk'})

# Extensions that require CRLF line endings
CRLF_EXTENSIONS = frozenset({'.pas', '.dpr', '.dpk', '.dfm', '.fmx', '.dproj', '.groupproj'})

# Form files: text format expected; non-ASCII characters only as #<n> codepoints
FORM_EXTENSIONS = frozenset({'.dfm', '.fmx'})

# First bytes of a binary form file (resource header or bare TPF0 stream)
BINARY_FORM_SIGNATURES = (b'TPF0', b'\xff\x0a')

# All extensions this tool cares about
ALL_EXTENSIONS = BOM_EXTENSIONS | CRLF_EXTENSIONS


class FileStatus(NamedTuple):
    path: Path
    has_bom: bool
    has_crlf: bool
    has_lone_lf: bool     # LF not preceded by CR — indicates LF-only or mixed endings
    needs_bom: bool       # Whether BOM is required for this extension
    needs_crlf: bool      # Whether CRLF is required for this extension
    not_utf8: bool = False        # Bytes are not valid UTF-8 (legacy ANSI, UTF-16)
    raw_non_ascii: bool = False   # Text form file with raw non-ASCII bytes
    binary: bool = False          # Binary form file — nothing is checked or changed

    @property
    def bom_ok(self) -> bool:
        return not self.needs_bom or self.has_bom

    @property
    def crlf_ok(self) -> bool:
        return not self.needs_crlf or not self.has_lone_lf

    @property
    def encoding_ok(self) -> bool:
        # A BOM in front of bytes that are not UTF-8 is as wrong as a missing BOM.
        return self.bom_ok and not (self.needs_bom and self.not_utf8)

    @property
    def ok(self) -> bool:
        return self.encoding_ok and self.crlf_ok and not self.raw_non_ascii

    @property
    def issues(self) -> list[str]:
        problems = []
        if self.needs_bom and self.not_utf8:
            problems.append(
                'not valid UTF-8 (legacy ANSI or UTF-16) — convert to UTF-8 with BOM '
                'in the IDE or an editor; --fix does not change the encoding'
            )
        elif not self.bom_ok:
            problems.append('missing UTF-8 BOM')
        if not self.crlf_ok:
            problems.append('LF-only line endings (CRLF required)')
        if self.raw_non_ascii:
            problems.append(
                "raw non-ASCII bytes or a BOM in a form file — form files are pure ASCII, "
                "write characters as #<n> codepoints (e.g. 'Stra'#223'e'); not fixed automatically"
            )
        return problems


def inspect_file(filepath: Path) -> FileStatus:
    """Read a file and determine its encoding status."""
    ext = filepath.suffix.lower()
    needs_bom = ext in BOM_EXTENSIONS
    needs_crlf = ext in CRLF_EXTENSIONS

    with open(filepath, 'rb') as fh:
        content = fh.read()

    # Binary form files (Delphi 5-era default, still loadable): bytes must stay as they are.
    if ext in FORM_EXTENSIONS and content.startswith(BINARY_FORM_SIGNATURES):
        return FileStatus(filepath, False, False, False, False, False, binary=True)

    has_bom = content.startswith(UTF8_BOM)
    if needs_bom and ext in BOM_ONLY_IF_NON_ASCII and content.isascii():
        needs_bom = False

    try:
        content.decode('utf-8')
        not_utf8 = False
    except UnicodeDecodeError:
        not_utf8 = True

    # UTF-16 encodes a line break as two bytes each; byte-wise CRLF logic would corrupt it.
    if content.startswith((b'\xff\xfe', b'\xfe\xff')):
        needs_crlf = False

    # Detect line endings
    # has_lone_lf = True means there is at least one LF not preceded by CR
    has_crlf = b'\r\n' in content
    has_lone_lf = bool(re.search(b'(?<!\r)\n', content))

    return FileStatus(
        path=filepath,
        has_bom=has_bom,
        has_crlf=has_crlf,
        has_lone_lf=has_lone_lf,
        needs_bom=needs_bom,
        needs_crlf=needs_crlf,
        not_utf8=not_utf8,
        raw_non_ascii=ext in FORM_EXTENSIONS and not content.isascii(),
    )


def fix_file(status: FileStatus) -> bool:
    """
    Fix encoding issues in a file.

    Returns True if the file was modified.
    Writes UTF-8 BOM if required, missing, and the content is valid UTF-8 — a BOM in
    front of ANSI bytes would declare an encoding the file does not have.
    Converts line endings to CRLF if required and LF-only/mixed.
    """
    if status.ok:
        return False

    with open(status.path, 'rb') as fh:
        content = fh.read()

    original = content

    # Add BOM if missing and required
    if status.needs_bom and not status.has_bom and not status.not_utf8:
        content = UTF8_BOM + content

    # Normalize to CRLF if required and there are lone LFs
    if status.needs_crlf and status.has_lone_lf:
        # Remove existing BOMs before line-ending conversion to avoid duplication
        working = content
        had_bom = working.startswith(UTF8_BOM)
        if had_bom:
            working = working[len(UTF8_BOM):]

        # Step 1: normalize all CRLF → LF
        working = working.replace(b'\r\n', b'\n')
        # Step 2: normalize standalone CR → LF
        working = working.replace(b'\r', b'\n')
        # Step 3: convert all LF → CRLF
        working = working.replace(b'\n', b'\r\n')

        if had_bom:
            working = UTF8_BOM + working
        content = working

    if content != original:
        with open(status.path, 'wb') as fh:
            fh.write(content)
        return True

    return False


def in_nested_repo(filepath: Path, root: Path) -> bool:
    """True if filepath lies in a repository nested below root (e.g. a git submodule)."""
    for parent in filepath.parents:
        if parent == root:
            return False
        if (parent / '.git').exists():
            return True
    return False


def collect_files(root: Path) -> list[Path]:
    """Collect all Delphi source files under a path."""
    if root.is_file():
        if root.suffix.lower() in ALL_EXTENSIONS:
            return [root]
        return []

    files: list[Path] = []
    for ext in ALL_EXTENSIONS:
        files.extend(root.rglob(f'*{ext}'))

    # Skip IDE history, VCS metadata and nested repositories (git submodules)
    skip_dirs = {'__history', '__recovery', '.git', 'node_modules'}
    files = [
        f for f in files
        if not any(part in skip_dirs for part in f.parts)
        and not in_nested_repo(f, root)
    ]

    return sorted(files)


def main() -> None:
    parser = argparse.ArgumentParser(
        description='Check and fix Delphi source file encoding (UTF-8 BOM + CRLF).',
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""
Rules:
  .pas                            UTF-8 BOM required + CRLF required
  .dpr / .dpk                     CRLF required; BOM required once the file is not pure ASCII
  .dfm / .fmx / .dproj / .groupproj  CRLF required (no BOM requirement)
  .dfm / .fmx                     no raw non-ASCII bytes; binary forms are skipped
  Repositories nested below the scanned directory (git submodules) are skipped.
  --fix never adds a BOM to a file that is not valid UTF-8.

Examples:
  python encoding_check.py src/                    Check all files
  python encoding_check.py src/ --fix              Fix all issues
  python encoding_check.py Main.Form.pas --fix     Fix single file
  python encoding_check.py src/ --summary          Show totals only
        """,
    )
    parser.add_argument('path', help='File or directory to check')
    parser.add_argument(
        '--fix', '-f',
        action='store_true',
        help='Automatically fix encoding issues',
    )
    parser.add_argument(
        '--summary', '-s',
        action='store_true',
        help='Print summary line only (suppress per-file output)',
    )
    parser.add_argument(
        '--verbose', '-v',
        action='store_true',
        help='Show OK files in addition to failures',
    )
    args = parser.parse_args()

    target = Path(args.path)
    if not target.exists():
        print(f'ERROR: Path not found: {target}', file=sys.stderr)
        sys.exit(1)

    files = collect_files(target)
    if not files:
        print(f'No Delphi source files found under {target}')
        sys.exit(0)

    issues: list[FileStatus] = []
    fixed_count = 0
    unfixed_count = 0

    for filepath in files:
        try:
            status = inspect_file(filepath)
        except OSError as exc:
            print(f'ERROR: Cannot read {filepath}: {exc}', file=sys.stderr)
            continue

        if not status.ok:
            issues.append(status)
            if not args.summary:
                label = '[FAIL]'
                print(f'{label} {filepath}')
                for issue in status.issues:
                    print(f'       {issue}')

            if args.fix:
                changed = fix_file(status)
                if changed:
                    fixed_count += 1
                    if not args.summary:
                        print(f'       -> Fixed')
                # Some issues need a human: ANSI sources, raw non-ASCII in form files.
                if not inspect_file(filepath).ok:
                    unfixed_count += 1
                    if not args.summary:
                        print(f'       -> Needs manual work')
        else:
            if args.verbose and not args.summary:
                label = '[SKIP]' if status.binary else '[OK]  '
                print(f'{label} {filepath}')

    # Summary
    total = len(files)
    issue_count = len(issues)

    if args.summary or issue_count > 0:
        print()

    print(f'Checked {total} file(s): {issue_count} issue(s) found', end='')
    if args.fix:
        print(f', {fixed_count} fixed, {unfixed_count} need manual work')
    else:
        print()

    if issue_count > 0 and not args.fix:
        print('Run with --fix to automatically correct issues.')
        sys.exit(1)
    if unfixed_count > 0:
        sys.exit(1)

    sys.exit(0)


if __name__ == '__main__':
    main()
