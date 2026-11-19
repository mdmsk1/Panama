# Panama notebook CSV export

This repository includes a standard-library Python exporter for the notebooks in
[`samanthamckay183/Sam-Deforestation-Repository`](https://github.com/samanthamckay183/Sam-Deforestation-Repository).

Run from the repository root:

```bash
python scripts/export_notebooks_to_csv.py
```

The script downloads the upstream `main` archive and creates
`exports/notebook_cells.csv`. Each CSV row represents one notebook cell and
contains its notebook path, cell type, source text, execution count, and saved
textual output as JSON. CSV quoting preserves newlines and commas in cell
content.

This exports code and results already saved in the notebooks; it does not run
notebook code. In particular, it does not generate pixel-level raster/vector
CSVs or execute Google Earth Engine tasks. Image/binary output payloads are not
embedded, though their MIME types are recorded.
