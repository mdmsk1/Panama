#!/usr/bin/env python3
"""Export the public source repository and its saved notebook cells.

The repository archive is copied to exports/sam_deforestation_repository,
including notebooks and tracked data files such as RDS files. A separate UTF-8
CSV contains notebook cell source and saved textual outputs for convenient
analysis in R. This does not execute notebooks or download Google Earth Engine
assets; those require Earth Engine authentication and access to the source
project.
"""

from __future__ import annotations

import csv
import io
import json
import sys
import urllib.request
import zipfile
from pathlib import Path, PurePosixPath
from typing import Any

REPOSITORY = "samanthamckay183/Sam-Deforestation-Repository"
BRANCH = "main"
OUTPUT_DIR = Path("exports/sam_deforestation_repository")
CSV_OUTPUT = Path("exports/notebook_cells.csv")


def as_text(value: Any) -> str:
    """Normalize Jupyter's string-or-list text values."""
    if isinstance(value, list):
        return "".join(str(part) for part in value)
    if value is None:
        return ""
    return str(value)


def saved_output(output: dict[str, Any]) -> dict[str, Any]:
    """Keep textual saved results and report omitted/binary MIME types."""
    result: dict[str, Any] = {"output_type": output.get("output_type", "")}
    if "name" in output:
        result["name"] = output["name"]

    data = output.get("data")
    if isinstance(data, dict):
        text_data: dict[str, Any] = {}
        for mime, value in data.items():
            if mime.startswith("text/"):
                text_data[mime] = as_text(value)
            elif mime == "application/json":
                text_data[mime] = value
        result["data"] = text_data
        result["available_mime_types"] = sorted(data.keys())
    if "text" in output:
        result["text"] = as_text(output["text"])
    if output.get("output_type") == "error":
        result["ename"] = output.get("ename", "")
        result["evalue"] = output.get("evalue", "")
        result["traceback"] = output.get("traceback", [])
    return result


def download_archive() -> bytes:
    url = f"https://api.github.com/repos/{REPOSITORY}/zipball/{BRANCH}"
    request = urllib.request.Request(
        url,
        headers={"User-Agent": "Panama-notebook-csv-exporter", "Accept": "application/vnd.github+json"},
    )
    with urllib.request.urlopen(request, timeout=120) as response:
        return response.read()


def safe_repository_path(archive_path: str) -> Path | None:
    """Remove GitHub's archive root and reject unsafe archive member paths."""
    member = PurePosixPath(archive_path)
    if len(member.parts) < 2 or member.is_absolute() or ".." in member.parts:
        return None
    relative = Path(*member.parts[1:])
    if relative.is_absolute() or ".." in relative.parts:
        return None
    return relative


def main() -> int:
    try:
        archive = download_archive()
        rows: list[dict[str, Any]] = []
        exported_files = 0
        with zipfile.ZipFile(io.BytesIO(archive)) as bundle:
            notebooks = sorted(
                name for name in bundle.namelist()
                if name.endswith(".ipynb") and "/" in name
            )
            if not notebooks:
                raise RuntimeError("No .ipynb files were found in the downloaded repository archive.")

            # Copy all tracked source-repository files, not just notebook cells.
            for archive_path in bundle.namelist():
                relative_path = safe_repository_path(archive_path)
                if relative_path is None:
                    continue
                if archive_path.endswith("/"):
                    continue
                destination = OUTPUT_DIR / relative_path
                destination.parent.mkdir(parents=True, exist_ok=True)
                destination.write_bytes(bundle.read(archive_path))
                exported_files += 1

            for archive_path in notebooks:
                notebook_path = archive_path.split("/", 1)[1]
                notebook = json.loads(bundle.read(archive_path).decode("utf-8"))
                for index, cell in enumerate(notebook.get("cells", [])):
                    outputs = cell.get("outputs", [])
                    rows.append({
                        "source_repository": f"https://github.com/{REPOSITORY}",
                        "notebook_path": notebook_path,
                        "cell_index": index,
                        "cell_type": cell.get("cell_type", ""),
                        "execution_count": cell.get("execution_count"),
                        "source": as_text(cell.get("source", "")),
                        "outputs_json": json.dumps(
                            [saved_output(item) for item in outputs],
                            ensure_ascii=False,
                        ),
                    })

        CSV_OUTPUT.parent.mkdir(parents=True, exist_ok=True)
        with CSV_OUTPUT.open("w", encoding="utf-8", newline="") as csv_file:
            writer = csv.DictWriter(
                csv_file,
                fieldnames=[
                    "source_repository", "notebook_path", "cell_index", "cell_type",
                    "execution_count", "source", "outputs_json",
                ],
                quoting=csv.QUOTE_MINIMAL,
            )
            writer.writeheader()
            writer.writerows(rows)
        print(f"Copied {exported_files} repository files to {OUTPUT_DIR}")
        print(f"Wrote {len(rows)} notebook cells from {len(notebooks)} notebooks to {CSV_OUTPUT}")
        print("Import the CSV in R with: read.csv('exports/notebook_cells.csv', fileEncoding='UTF-8', stringsAsFactors=FALSE)")
        print("Google Earth Engine assets are not in the GitHub archive and require separate authenticated exports.")
        return 0
    except Exception as exc:
        print(f"Export failed: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
