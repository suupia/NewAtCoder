#!/usr/bin/env python3
"""Bundle a Haskell Main.hs and its imported Lib.* modules into a single Main.hs."""

from __future__ import annotations

import re
import sys
from pathlib import Path
from typing import Iterable


PRAGMA_RE = re.compile(r"^\s*\{-\#\s*LANGUAGE\s+(.+?)\s*\#-\}\s*$")
MODULE_START_RE = re.compile(r"^module\s+[A-Za-z0-9_'.]+\b")
IMPORT_RE = re.compile(
    r"^import\s+(?:qualified\s+)?(?:safe\s+)?([A-Za-z0-9_'.]+)(?:\s|$|\()"
)


def find_lib_root(start_dir: Path | None = None) -> Path:
    """Locate atcoder-haskell/src relative to this script or working directory."""
    script_based = Path(__file__).resolve().parent.parent / "atcoder-haskell" / "src"
    if script_based.is_dir():
        return script_based

    if start_dir is not None:
        for parent in [start_dir, *start_dir.parents]:
            candidate = parent / "atcoder-haskell" / "src"
            if candidate.is_dir():
                return candidate

    raise FileNotFoundError("Could not locate atcoder-haskell/src directory")


def parse_haskell_file(path: Path) -> tuple[list[str], list[str], list[str], list[str], str]:
    """Parse a Haskell file into (leading_comments, language_pragmas, lib_imports, ext_imports, body).

    Handles multi-line module headers and multi-line import statements.
    """
    lines = path.read_text(encoding="utf-8").splitlines(keepends=True)
    n = len(lines)
    i = 0

    leading_comments: list[str] = []
    pragmas: list[str] = []
    lib_imports: list[str] = []
    ext_imports: list[str] = []
    body_lines: list[str] = []

    in_header = True
    seen_module = False
    while i < n:
        line = lines[i]
        stripped = line.strip()

        if in_header:
            # Language pragma (single-line)
            m_pragma = PRAGMA_RE.match(line)
            if m_pragma:
                pragmas.append(line.rstrip("\r\n"))
                i += 1
                continue

            # Blank line before module/imports
            if stripped == "":
                i += 1
                continue

            # Comment before module/imports
            if stripped.startswith("--"):
                if not seen_module:
                    leading_comments.append(line.rstrip("\r\n"))
                i += 1
                continue

            # Module declaration (possibly multi-line until 'where')
            if MODULE_START_RE.match(line):
                seen_module = True
                while i < n and not re.search(r"\bwhere\b", lines[i]):
                    i += 1
                i += 1  # skip the line containing 'where'
                continue

            # Import declaration (possibly multi-line via indented continuation)
            m_imp = IMPORT_RE.match(line)
            if m_imp:
                mod_name = m_imp.group(1)
                imp_chunk = [line.rstrip("\r\n")]
                i += 1
                while i < n:
                    next_line = lines[i]
                    next_stripped = next_line.strip()
                    # Continuation lines are indented and non-empty
                    if next_stripped != "" and (
                        next_line[0].isspace() and not next_stripped.startswith("--")
                    ):
                        imp_chunk.append(next_line.rstrip("\r\n"))
                        i += 1
                    else:
                        break
                full_imp = "\n".join(imp_chunk)
                if mod_name.startswith("Lib."):
                    lib_imports.append(mod_name)
                else:
                    ext_imports.append(full_imp)
                continue

            # Reached first non-header code line
            in_header = False

        body_lines.append(line)
        i += 1

    # Trim leading blank lines from body
    while body_lines and body_lines[0].strip() == "":
        body_lines.pop(0)

    return leading_comments, pragmas, lib_imports, ext_imports, "".join(body_lines).rstrip()


def normalize_import(imp: str) -> str:
    """Normalize whitespace in an import statement for deduplication."""
    return re.sub(r"\s+", " ", imp.strip())


def dedupe_preserve_order(items: Iterable[str], key_fn=lambda x: x) -> list[str]:
    seen: set[str] = set()
    result: list[str] = []
    for item in items:
        k = key_fn(item)
        if k not in seen:
            seen.add(k)
            result.append(item)
    return result


def bundle(main_path: Path) -> str:
    lib_root = find_lib_root(main_path.resolve().parent)

    visited: set[str] = set()
    ordered_libs: list[tuple[str, str]] = []
    all_pragmas: list[str] = []
    all_ext_imports: list[str] = []

    def visit_lib(mod_name: str) -> None:
        if mod_name in visited:
            return
        visited.add(mod_name)

        rel_path = Path(*mod_name.split(".")).with_suffix(".hs")
        lib_file = lib_root / rel_path
        if not lib_file.is_file():
            raise FileNotFoundError(f"Library module not found: {lib_file}")

        _, pragmas, lib_imps, ext_imps, body = parse_haskell_file(lib_file)
        for dep in lib_imps:
            visit_lib(dep)

        all_pragmas.extend(pragmas)
        all_ext_imports.extend(ext_imps)
        if body:
            ordered_libs.append((mod_name, body))

    main_leading_comments, main_pragmas, main_lib_imps, main_ext_imports, main_body = parse_haskell_file(main_path)
    for dep in main_lib_imps:
        visit_lib(dep)

    all_pragmas.extend(main_pragmas)
    all_ext_imports.extend(main_ext_imports)

    # Deduplicate pragmas and external imports
    unique_pragmas = dedupe_preserve_order(all_pragmas, key_fn=lambda p: re.sub(r"\s+", " ", p.strip()))
    unique_imports = dedupe_preserve_order(all_ext_imports, key_fn=normalize_import)

    # If Lib.Grid is bundled, prefer `import Data.Array.ST hiding (modifyArray)`
    # over bare `import Data.Array.ST` to avoid ambiguity with Lib.Grid.modifyArray.
    if "Lib.Grid" in visited:
        has_hiding = any(
            normalize_import(imp).startswith("import Data.Array.ST hiding (modifyArray)")
            for imp in unique_imports
        )
        if has_hiding:
            unique_imports = [
                imp
                for imp in unique_imports
                if normalize_import(imp) != "import Data.Array.ST"
            ]

    sections: list[str] = []
    top_lines = [*main_leading_comments, *unique_pragmas]
    if top_lines:
        sections.append("\n".join(top_lines))

    sections.append("module Main where")

    if unique_imports:
        sections.append("\n".join(unique_imports))

    for mod_name, body in ordered_libs:
        sections.append(f"-- === {mod_name} ===\n{body}")

    if main_body:
        sections.append(f"-- === Main ===\n{main_body}")

    return "\n\n".join(sections) + "\n"


def main() -> int:
    if len(sys.argv) < 2:
        print("Usage: bundle.py <path/to/Main.hs>", file=sys.stderr)
        return 1

    target = Path(sys.argv[1])
    if not target.is_file():
        print(f"Error: File not found: {target}", file=sys.stderr)
        return 1

    sys.stdout.write(bundle(target))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
