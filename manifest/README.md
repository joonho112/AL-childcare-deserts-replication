# Integrity manifest

`pipeline_manifest.csv` is a SHA-256 ledger of every artifact this package
touches. It lets a reader confirm that the shipped results are exactly the ones
the paper reports, and it records the checksums of the restricted and public
source inputs the package does **not** ship.

## Columns

| Column | Meaning |
|---|---|
| `layer` | `registry`, `result-table`, `result-figure`, or `source-*`. |
| `path` | Repository-relative path (committed results) or `<restricted-data>/<asset>` (source inputs, not shipped). |
| `sha256` | SHA-256 digest of the file. |
| `bytes` | File size for committed results; blank for source inputs. |
| `availability` | `committed` (ships in this repo; verified), `restricted` (DHR/Melissa; obtain per `data/DATA_ACCESS.md`), or `public-fetch` (re-downloadable public data). |
| `role` | Human description of the artifact. |

`committed` rows are the results in `outputs/` (the frozen `key_numbers.csv`
registry, the publication tables `T1`–`T6`, the figures `F1`–`F8`, and the
aggregate result tables). `restricted` / `public-fetch` rows carry only a
checksum: they identify the source files a full rebuild consumes so a
data-holder can confirm they have the exact inputs used in the study. See
`provenance/source_manifest.csv` for the provenance narrative.

## Verify the shipped results

From the repository root:

```sh
Rscript manifest/verify_outputs.R
```

It recomputes the SHA-256 of every `committed` file, compares it to the ledger,
prints an `N OK, N FAIL, N skipped` summary, and exits non-zero on any mismatch
or missing file. Source inputs (`restricted` / `public-fetch`) are skipped
unless you have placed them locally. Base R only.

A pure-shell check of the committed rows:

```sh
awk -F',' 'NR>1 && $5=="\"committed\"" {gsub(/"/,"",$2); gsub(/"/,"",$3); print $3"  "$2}' \
  manifest/pipeline_manifest.csv | shasum -a 256 -c
```
