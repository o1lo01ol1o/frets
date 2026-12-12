#!/usr/bin/env python3
"""
Build and query a flat-file catalog of the music21 core corpus.

The script scans the music21 corpus for MusicXML sources, persists their
metadata and XML payload into a JSON catalog, and offers a simple query
interface to resolve works by composer and title.

Usage examples:

  # Rebuild the catalog at the default location (build/music21_corpus_catalog.json).
  python3 scripts/music21_corpus_catalog.py build

  # Rebuild a catalog at a custom path, overwriting existing entries.
  python3 scripts/music21_corpus_catalog.py build --catalog /tmp/corpus.json

  # Query for a specific work and write the XML payload to stdout.
  python3 scripts/music21_corpus_catalog.py query --composer "Bach, Johann Sebastian" \\
      --title "Christus, der uns selig macht" > bwv117.xml
"""

from __future__ import annotations

import argparse
import json
import sys
import unicodedata
import zipfile
from dataclasses import dataclass
from pathlib import Path
from typing import Dict, Iterator, List, Optional, Sequence

try:
  from music21 import corpus
except ImportError as exc:  # pragma: no cover - music21 is an external dependency
  corpus = None  # type: ignore[assignment]
  MUSIC21_IMPORT_ERROR: Optional[ImportError] = exc
else:
  MUSIC21_IMPORT_ERROR = None


ALLOWED_SUFFIXES = {".xml", ".musicxml", ".mxl"}
DEFAULT_CATALOG_PATH = Path("build") / "music21_corpus_catalog.json"


def require_music21() -> None:
  if corpus is None:
    raise SystemExit(
        "music21 is required for this script.\n"
        "Install it with `pip install music21` (or the equivalent for your environment)."
    )


def normalise(value: str) -> str:
  return unicodedata.normalize("NFC", value.strip())


def canonical(value: str) -> str:
  return normalise(value).casefold()


@dataclass(frozen=True)
class CorpusPiece:
  composer: str
  title: str
  identifier: str
  absolute_path: Path
  file_suffix: str
  xml: str

  @property
  def composer_normalised(self) -> str:
    return canonical(self.composer)

  @property
  def title_normalised(self) -> str:
    return canonical(self.title)


def serialise_piece(piece: CorpusPiece) -> Dict[str, str]:
  return {
      "composer": piece.composer,
      "composer_normalized": piece.composer_normalised,
      "title": piece.title,
      "title_normalized": piece.title_normalised,
      "identifier": piece.identifier,
      "absolute_path": str(piece.absolute_path),
      "file_suffix": piece.file_suffix,
      "xml": piece.xml,
  }


def write_catalog(path: Path, entries: List[Dict[str, str]], pretty: bool) -> None:
  payload = {"version": 1, "entries": entries}
  indent = 2 if pretty else None
  with path.open("w", encoding="utf-8") as handle:
    json.dump(payload, handle, ensure_ascii=False, indent=indent)
    handle.write("\n")


def load_catalog(path: Path) -> List[Dict[str, str]]:
  with path.open("r", encoding="utf-8") as handle:
    data = json.load(handle)
  if isinstance(data, dict) and "entries" in data:
    entries = data["entries"]
  elif isinstance(data, list):
    entries = data
  else:
    raise ValueError(f"Unrecognised catalog format in {path}")
  normalised_entries: List[Dict[str, str]] = []
  for entry in entries:
    if not isinstance(entry, dict):
      continue
    composer = entry.get("composer", "")
    title = entry.get("title", "")
    entry.setdefault("composer_normalized", canonical(composer))
    entry.setdefault("title_normalized", canonical(title))
    normalised_entries.append(entry)
  return normalised_entries


def extract_entry_identifiers(entry) -> List[str]:
  candidates: List[str] = []
  attr_names = [
      "sourcePath",
      "path",
      "filePath",
      "workId",
      "opusLink",
      "searchKey",
      "title",
  ]
  for name in attr_names:
    value = getattr(entry, name, None)
    if isinstance(value, str) and value.strip():
      candidates.append(value.strip())
  # Some metadata entries expose file paths as lists.
  for list_attr in ("filePaths", "alternateFilePaths", "alternatePaths"):
    values = getattr(entry, list_attr, None)
    if isinstance(values, (list, tuple, set)):
      for item in values:
        if isinstance(item, str) and item.strip():
          candidates.append(item.strip())
  if hasattr(entry, "get"):
    for key in ("sourcePath", "path", "filePath", "id", "searchKey"):
      try:
        value = entry.get(key)  # type: ignore[call-arg]
      except Exception:
        continue
      if isinstance(value, str) and value.strip():
        candidates.append(value.strip())
  cleaned: List[str] = []
  seen: set[str] = set()
  for candidate in candidates:
    if candidate not in seen:
      seen.add(candidate)
      cleaned.append(candidate)
  return cleaned


def build_metadata_index(core) -> dict[str, object]:
  index: dict[str, object] = {}
  bundle = getattr(core, "metadataBundle", [])
  for entry in bundle:
    identifiers = extract_entry_identifiers(entry)
    for identifier in identifiers:
      lowered = identifier.strip()
      if not lowered:
        continue
      index.setdefault(lowered, entry)
      index.setdefault(lowered.lower(), entry)
      index.setdefault(Path(lowered).stem, entry)
      index.setdefault(Path(lowered).stem.lower(), entry)
  return index


def find_metadata_for_path(
    metadata_index: dict[str, object],
    relative_path: str,
) -> Optional[object]:
  keys = [
      relative_path,
      relative_path.lower(),
      Path(relative_path).stem,
      Path(relative_path).stem.lower(),
  ]
  for key in keys:
    entry = metadata_index.get(key)
    if entry is not None:
      return entry
  return None


def best_metadata_value(entry, *candidates: str, default: str) -> str:
  for candidate in candidates:
    value = getattr(entry, candidate, None)
    if isinstance(value, str) and value.strip():
      return normalise(value)
  if hasattr(entry, "get"):
    for candidate in candidates:
      try:
        value = entry.get(candidate)  # type: ignore[call-arg]
      except Exception:
        continue
      if isinstance(value, str) and value.strip():
        return normalise(value)
  return normalise(default)


def read_xml_text(path: Path) -> Optional[str]:
  suffix = path.suffix.lower()
  if suffix in {".xml", ".musicxml"}:
    try:
      return path.read_text(encoding="utf-8")
    except UnicodeDecodeError:
      return path.read_text(encoding="utf-8", errors="ignore")
  if suffix == ".mxl":
    try:
      with zipfile.ZipFile(path) as archive:
        for name in archive.namelist():
          if name.lower().endswith(".xml"):
            data = archive.read(name)
            for encoding in ("utf-8", "latin-1"):
              try:
                return data.decode(encoding)
              except UnicodeDecodeError:
                continue
            return data.decode("utf-8", errors="ignore")
    except zipfile.BadZipFile:
      return None
  return None


def discover_corpus_pieces() -> Iterator[CorpusPiece]:
  require_music21()
  core = corpus.corpora.CoreCorpus()
  metadata_index = build_metadata_index(core)
  packaged_root = Path(corpus.__file__).resolve().parent

  candidate_paths = [
      Path(path) if not isinstance(path, Path) else path
      for path in core.getPaths()
  ]
  unique_paths: List[Path] = []
  seen_candidate: set[Path] = set()
  for path in candidate_paths:
    path_obj = Path(path)
    try:
      resolved = path_obj.resolve()
    except FileNotFoundError:
      continue
    if not resolved.exists():
      continue
    if resolved in seen_candidate:
      continue
    seen_candidate.add(resolved)
    unique_paths.append(resolved)
  existing_paths = unique_paths
  if not existing_paths:
    raise SystemExit("Unable to locate any music21 corpus files on disk.")

  seen_identifiers: set[str] = set()
  seen_paths: set[Path] = set()

  for file_path in existing_paths:
    file_path = Path(file_path)
    if not file_path.is_file():
      continue
    suffix = file_path.suffix.lower()
    if suffix not in ALLOWED_SUFFIXES:
      continue
    try:
      relative_path = file_path.relative_to(packaged_root)
    except ValueError:
      relative_path = Path(file_path.name)
    relative_key = relative_path.as_posix()
    resolved_path = file_path.resolve()
    if resolved_path in seen_paths:
      continue
    metadata_entry = find_metadata_for_path(metadata_index, relative_key)
    if metadata_entry is None:
      metadata_entry = find_metadata_for_path(metadata_index, file_path.stem)
    relative_parts = relative_path.parts
    composer_guess = relative_parts[0].replace("_", " ") if relative_parts else "Unknown"
    title_guess = Path(relative_parts[-1]).stem.replace("_", " ") if relative_parts else file_path.stem.replace("_", " ")
    composer = (
        best_metadata_value(
            metadata_entry,
            "composer",
            "composerStr",
            "composerName",
            "composerLastName",
            default=composer_guess,
        )
        if metadata_entry is not None
        else normalise(composer_guess)
    )
    title = (
        best_metadata_value(
            metadata_entry,
            "title",
            "movementName",
            "movementNumber",
            "commonTitle",
            "workTitle",
            "fileName",
            default=title_guess,
        )
        if metadata_entry is not None
        else normalise(title_guess)
    )
    identifier_candidates: List[str] = []
    if metadata_entry is not None:
      identifier_candidates.extend(extract_entry_identifiers(metadata_entry))
    identifier_candidates.append(relative_key)
    identifier_candidates.append(file_path.stem)
    identifier = next((candidate for candidate in identifier_candidates if candidate.strip()), relative_key)
    identifier = identifier.strip()
    if identifier.lower() in seen_identifiers:
      continue
    xml_text = read_xml_text(file_path)
    if xml_text is None:
      continue
    seen_identifiers.add(identifier.lower())
    seen_paths.add(resolved_path)
    yield CorpusPiece(
        composer=composer,
        title=title,
        identifier=identifier,
        absolute_path=resolved_path,
        file_suffix=suffix,
        xml=xml_text,
    )


def command_build(args: argparse.Namespace) -> None:
  require_music21()
  catalog_path = Path(args.catalog)
  catalog_path.parent.mkdir(parents=True, exist_ok=True)
  entries: List[Dict[str, str]] = []
  inserted = 0
  for piece in discover_corpus_pieces():
    entries.append(serialise_piece(piece))
    inserted += 1
    if inserted % 25 == 0 and args.verbose:
      print(f"[build] catalogued {inserted} pieces...", file=sys.stderr)
  write_catalog(catalog_path, entries, pretty=args.pretty)
  if args.verbose:
    print(f"[build] wrote {inserted} pieces to {catalog_path}", file=sys.stderr)


def find_entry(
    entries: Sequence[Dict[str, str]],
    composer: str,
    title: str,
) -> Optional[Dict[str, str]]:
  target_composer = canonical(composer)
  target_title = canonical(title)
  for entry in entries:
    if (
        entry.get("composer_normalized") == target_composer
        and entry.get("title_normalized") == target_title
    ):
      return entry
  return None


def command_query(args: argparse.Namespace) -> None:
  catalog_path = Path(args.catalog)
  if not catalog_path.exists():
    raise SystemExit(f"Catalog not found: {catalog_path}")
  entries = load_catalog(catalog_path)
  entry = find_entry(entries, args.composer, args.title)
  if entry is None:
    raise SystemExit(
        f"No entry found for composer='{args.composer}' title='{args.title}'."
    )
  xml_text = entry.get("xml", "")
  identifier = entry.get("identifier", f"{args.composer} - {args.title}")
  if args.output:
    output_path = Path(args.output)
    output_path.write_text(xml_text, encoding="utf-8")
    if args.verbose:
      print(f"[query] wrote XML for '{identifier}' to {output_path}", file=sys.stderr)
  else:
    sys.stdout.write(xml_text)


def parse_args(argv: Optional[Sequence[str]] = None) -> argparse.Namespace:
  parser = argparse.ArgumentParser(
      description="Create and query a JSON catalog of the music21 corpus.",
  )
  subparsers = parser.add_subparsers(dest="command", required=True)

  build_parser = subparsers.add_parser(
      "build",
      help="Scan the music21 corpus and persist MusicXML payloads into a JSON catalog.",
  )
  build_parser.add_argument(
      "--catalog",
      type=Path,
      default=DEFAULT_CATALOG_PATH,
      help=f"Path to the catalog file (default: {DEFAULT_CATALOG_PATH}).",
  )
  build_parser.add_argument(
      "--pretty",
      action="store_true",
      help="Pretty-print JSON output (larger file, easier to inspect).",
  )
  build_parser.add_argument(
      "--verbose",
      action="store_true",
      help="Emit progress updates to stderr.",
  )
  build_parser.set_defaults(func=command_build)

  query_parser = subparsers.add_parser(
      "query",
      help="Resolve a work from the catalog by composer and title.",
  )
  query_parser.add_argument(
      "--catalog",
      type=Path,
      default=DEFAULT_CATALOG_PATH,
      help=f"Path to the catalog file (default: {DEFAULT_CATALOG_PATH}).",
  )
  query_parser.add_argument(
      "--composer",
      required=True,
      help="Composer name to match (case-insensitive).",
  )
  query_parser.add_argument(
      "--title",
      required=True,
      help="Work title to match (case-insensitive).",
  )
  query_parser.add_argument(
      "--output",
      help="Optional file path to write the MusicXML payload. Defaults to stdout.",
  )
  query_parser.add_argument(
      "--verbose",
      action="store_true",
      help="Emit diagnostic messages to stderr.",
  )
  query_parser.set_defaults(func=command_query)

  return parser.parse_args(argv)


def main(argv: Optional[Sequence[str]] = None) -> None:
  if MUSIC21_IMPORT_ERROR is not None:
    raise SystemExit(
        "music21 could not be imported. "
        f"Original error: {MUSIC21_IMPORT_ERROR}."
    )
  args = parse_args(argv)
  args.func(args)


if __name__ == "__main__":
  main()
