"""Stage VDOE school-level SPSF releases without deriving ratings from scores."""

import argparse
import csv
import hashlib
import json
import math
from pathlib import Path
import re
import shutil
import unicodedata
from urllib.parse import urlparse


CATEGORIES = {
    2025: ("Distinguished", "On Track", "Off Track", "Needs Intensive Support"),
    2026: ("Distinguished", "Meets Expectations", "Approaching Expectations",
           "Needs Intensive Support"),
}
NOT_RATED = ("New School", "Not Rated", "Insufficient Data", "Too Small")
MISSING = {"", "-", "—", "*", "^", "<", "n/a", "na", "suppressed"}
VDOE_HOSTS = {"doe.virginia.gov", "www.doe.virginia.gov", "schoolquality.virginia.gov"}


def text(value):
    return "" if value is None else str(value).strip()


def key(value):
    value = unicodedata.normalize("NFKC", text(value)).casefold()
    return " ".join(re.findall(r"[^\W_]+", value, re.UNICODE))


def division_key(value):
    return re.sub(r" (?:public schools|school division)$", "", key(value))


def norm_label(value):
    return text(value).casefold().replace("-", " ")


def official_rating(value, year):
    labels = {norm_label(label): label for label in (*CATEGORIES[year], *NOT_RATED)}
    if text(value).casefold() in MISSING:
        return None
    try:
        return labels[norm_label(value)]
    except KeyError as exc:
        raise ValueError(f"Unknown {year} SPSF category {value!r}; check the source column") from exc


def official_score(value):
    value = text(value)
    if value.casefold() in MISSING:
        return None
    try:
        score = float(value)
    except ValueError as exc:
        raise ValueError(f"Not an SPSF score: {value!r}") from exc
    if not math.isfinite(score) or score < 0:
        raise ValueError(f"Invalid SPSF score: {value!r}")
    return value


def file_rows(path, sheet, header_row):
    """Yield nonblank rows, with the selected header followed by data."""
    if header_row < 1:
        raise ValueError("header_row is one-based")
    if path.suffix.lower() == ".csv":
        with path.open(encoding="utf-8-sig", newline="") as stream:
            for i, row in enumerate(csv.reader(stream), start=1):
                if i >= header_row and any(text(value) for value in row):
                    yield row
    elif path.suffix.lower() == ".xlsx":
        from openpyxl import load_workbook
        book = load_workbook(path, read_only=True, data_only=True)
        try:
            if sheet is None or sheet not in book.sheetnames:
                raise ValueError(f"Choose the school-level worksheet from {book.sheetnames}")
            for row in book[sheet].iter_rows(min_row=header_row, values_only=True):
                if any(text(value) for value in row):
                    yield row
        finally:
            book.close()
    else:
        raise ValueError(f"Expected CSV or XLSX, got {path.name}")


def name_index(schools, renames, year, accept_current_names=False, source_names=None):
    rename_index = {row["school_id"]: row for row in renames}
    source_names = source_names or {}
    if not source_names.keys() <= {row["school_id"] for row in schools}:
        raise ValueError(f"{year}: workbook alias references an unknown dashboard school")
    if any(not key(name) for name in source_names.values()):
        raise ValueError(f"{year}: workbook alias is blank")
    index = {}
    for school in schools:
        sid = school["school_id"]
        alias = rename_index.get(sid)
        current = school["school_name"]
        # The revised 2024-25 workbook sometimes uses a verified 2025-26
        # name for the same school. Opt in explicitly for that release.
        if alias and year < int(alias["first_current_year"]):
            names = [alias["prior_name"]]
            if accept_current_names:
                names.append(current)
        else:
            names = [current]
        if sid in source_names:
            names.append(source_names[sid])
        for name in names:
            match = (division_key(school["division_name"]), key(name))
            index.setdefault(match, set()).add(sid)
    return index


def stage_release(spec, year, path, index):
    columns = spec["columns"]
    if not {"division", "school", "rating"} <= columns.keys():
        raise ValueError(f"{year} needs division, school and final SPSF rating columns")
    if not columns.keys() <= {"division", "school", "rating", "score"}:
        raise ValueError("Unknown column role")
    if len(set(columns.values())) != len(columns):
        raise ValueError("Each column role must use a separate source column")
    rows = iter(file_rows(path, spec.get("sheet"), spec.get("header_row", 1)))
    headers = [text(v) for v in next(rows, ())]
    if any(headers.count(name) != 1 for name in columns.values()):
        raise ValueError(f"{year}: a mapped column is missing or ambiguous; found {headers}")
    positions = {role: headers.index(name) for role, name in columns.items()}
    staged, unresolved, identities, matched = [], [], set(), set()
    footer_seen = False
    for row in rows:
        if footer_seen:
            raise ValueError(f"{year}: found an unexpected row after the release date footer")
        if (re.fullmatch(r"Results as of [A-Za-z]+ [0-9]{1,2},\s*[0-9]{4}", text(row[0]))
                and not any(text(cell) for cell in row[1:])):
            footer_seen = True
            continue
        if len(row) <= max(positions.values()):
            row = list(row) + [None] * (max(positions.values()) + 1 - len(row))
        values = {role: row[pos] for role, pos in positions.items()}
        identity = (division_key(values["division"]), key(values["school"]))
        if not all(identity):
            raise ValueError(f"{year}: selected worksheet must contain only school-level rows")
        if identity in identities:
            raise ValueError(f"{year}: duplicate source school {identity}")
        identities.add(identity)
        rating = official_rating(values["rating"], year)
        score = official_score(values.get("score"))
        ids = index.get(identity, set())
        if len(ids) != 1:
            unresolved.append((year, text(values["division"]), text(values["school"]),
                               "ambiguous match" if ids else "no match"))
            continue
        sid = next(iter(ids))
        if sid in matched:
            raise ValueError(f"{year}: multiple source rows resolve to school {sid}")
        matched.add(sid)
        # Unrated/suppressed fields are not computed from the score or counted as zero.
        if rating is not None:
            staged.append((sid, year, rating, score))
    return staged, unresolved, len(identities), len(matched)


def write_csv(path, fields, rows):
    with path.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(fields)
        writer.writerows(rows)


def build(config_path, data_dir, output, publish=False):
    config = json.loads(config_path.read_text(encoding="utf-8"))
    if set(config) != {"2025", "2026"}:
        raise ValueError("Provide one official school-level release specification for each year")
    with (data_dir / "schools.csv").open(encoding="utf-8-sig", newline="") as stream:
        schools = list(csv.DictReader(stream))
    with (data_dir / "school_renames.csv").open(encoding="utf-8-sig", newline="") as stream:
        renames = list(csv.DictReader(stream))
    rows, unresolved, audit, failures = [], [], {}, []
    for year in (2025, 2026):
        spec = config[str(year)]
        source = urlparse(spec["source_url"])
        if source.scheme != "https" or source.netloc not in VDOE_HOSTS:
            raise ValueError(f"{year}: identify the official VDOE release or download URL")
        path = config_path.parent / spec["file"]
        new, unknown, source_count, matched_count = stage_release(
            spec, year, path, name_index(schools, renames, year,
                                         spec.get("accept_current_names", False),
                                         spec.get("source_school_names")))
        rows.extend(new)
        unresolved.extend(unknown)
        rated = sum(row[2] in CATEGORIES[year] for row in new)
        with path.open("rb") as stream:
            digest = hashlib.file_digest(stream, "sha256").hexdigest()
        audit[str(year)] = dict(source_url=spec["source_url"], file=path.name,
                                sha256=digest, sheet=spec.get("sheet"),
                                header_row=spec.get("header_row", 1), columns=spec["columns"],
                                source_schools=source_count, matched_schools=matched_count,
                                matched_with_status=len(new), matched_with_rating=rated)
        if "archive_url" in spec:
            audit[str(year)]["archive_url"] = spec["archive_url"]
        if spec.get("accept_current_names", False):
            audit[str(year)]["accept_current_names"] = True
        if "source_school_names" in spec:
            audit[str(year)]["source_school_names"] = spec["source_school_names"]
        if (source_count < 1600 or matched_count / source_count < .95
                or rated < .85 * len(schools)):
            failures.append(str(year))
    output.mkdir(parents=True, exist_ok=True)
    write_csv(output / "school_official_ratings.csv",
              ("school_id", "year", "rating", "score"), sorted(rows))
    write_csv(output / "unmatched_schools.csv",
              ("year", "division_name", "school_name", "reason"), unresolved)
    (output / "source_audit.json").write_text(
        json.dumps(audit, indent=2) + "\n", encoding="utf-8")
    if publish:
        if failures:
            raise ValueError("Coverage gate failed for " + ", ".join(failures) +
                             "; review staged audit, nothing published")
        # Copy only the trackable outputs after both years pass, never the raw workbook.
        for src, name in (("school_official_ratings.csv", "school_official_ratings.csv"),
                          ("source_audit.json", "school_official_ratings_sources.json")):
            target = data_dir / name
            pending = target.with_suffix(target.suffix + ".tmp")
            shutil.copyfile(output / src, pending)
            pending.replace(target)
    return audit


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("config", type=Path, help="JSON source and column mapping")
    parser.add_argument("--data-dir", type=Path, default=Path("app/data"))
    parser.add_argument("--output", type=Path, default=Path("data-raw/input/manual/spsf/staged"))
    parser.add_argument("--publish", action="store_true",
                        help="Copy passing staged data into the frozen app snapshot")
    args = parser.parse_args()
    # Staging must never write an unvalidated file into the deployed snapshot.
    out = args.output.resolve()
    data = args.data_dir.resolve()
    if out == data or data in out.parents:
        parser.error("Choose a staging directory outside the app snapshot")
    print(json.dumps(build(args.config, args.data_dir, args.output, args.publish),
                     indent=2))


if __name__ == "__main__":
    main()
