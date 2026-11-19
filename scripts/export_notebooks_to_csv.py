#!/usr/bin/env python3
"""Export saved Jupyter notebook cells and textual outputs to a single CSV.

The UTF-8 CSV is designed for direct import into R (for example, with
read.csv("exports/notebook_cells.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)).
This archives code/markdown source and outputs already saved in the upstream
notebooks. It does not execute notebooks or export Earth Engine raster/vector
assets.
"""

from __future__ import annotations

import csv
import io
import json
import sys
import urllib.request
import zipfile
from pathlib import Path
from typing import Any

REPOSITORY = "samanthamckay183/Sam-Deforestation-Repository"
BRANCH = "main"
OUTPUT = Path("exports/notebook_cells.csv")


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


def main() -> int:
    try:
        archive = download_archive()
        rows: list[dict[str, Any]] = []
        with zipfile.ZipFile(io.BytesIO(archive)) as bundle:
            notebooks = sorted(
                name for name in bundle.namelist()
                if name.endswith(".ipynb") and "/" in name
            )
            if not notebooks:
                raise RuntimeError("No .ipynb files were found in the downloaded repository archive.")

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

        OUTPUT.parent.mkdir(parents=True, exist_ok=True)
        with OUTPUT.open("w", encoding="utf-8", newline="") as csv_file:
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
        print(f"Wrote {len(rows)} notebook cells from {len(notebooks)} notebooks to {OUTPUT}")
        print("Import in R with: read.csv('exports/notebook_cells.csv', fileEncoding='UTF-8', stringsAsFactors=FALSE)")
        print("Saved textual outputs are included; binary images and Earth Engine assets are not.")
        return 0
    except Exception as exc:
        print(f"Export failed: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
