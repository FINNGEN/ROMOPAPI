# sandbox

## export_precomputed_tables.sh

Exports all ROMOPAPI precomputed counts tables (`stratified_code_counts`,
`stratified_persons`, `stratified_measurements`, `code_counts`,
`observed_persons_counts_stratified`) from a BigQuery dataset to GCS:

```
<gcs_output_path>/
  <table_name>/
    schema.json                     BigQuery table schema
    data/<table_name>-*.parquet     Parquet shard(s), Snappy, native NULLs
```

BigQuery splits a table into several Parquet shards when it is larger than 1 GB,
hence the `data/` folder per table.

Uses `bq extract` (a server-side BigQuery job) rather than `bq query`, so it
stays fast on large production tables instead of paging rows through the CLI.

```
./export_precomputed_tables.sh [--dry-run] <project.dataset> <gcs_output_path>
```

- `project.dataset` — BigQuery project + dataset holding all the tables, e.g.
  `atlas-development-270609.finngen_omop_results_dev_5k`
- `gcs_output_path` — destination GCS path, e.g. `gs://mytmpbucket/tmp`
- `--dry-run` — skip the export; just check each table exists and print its
  row count
- `-h` / `--help` — full usage

Requires `bq`/`gsutil` (gcloud SDK) authenticated against the target project.

### Examples

Build environment (`AtlasDevelopment-5k`):

```
bash export_precomputed_tables.sh \
  atlas-development-270609.finngen_omop_results_dev_5k \
  gs://mytmpbucket/tmp
```

Preview environment:

```
bash export_precomputed_tables.sh \
  fg-production-sandbox-46.finngen_omop_result_dev \
  gs://fg-production-sandbox-46-red/JAVIER/tmp
```
