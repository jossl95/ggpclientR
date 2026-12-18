#!/usr/bin/env Rscript
# Download all GGS data, rounds 1 and 2 (latest versions), as Stata files, and consolidate it per round and wave.
#
#   Rscript download_ggs.R              # into data/
#   Rscript download_ggs.R other_dir    # elsewhere
#
# 1. sync the catalogue (ggp_client) and download every GGS dataset, keeping the .dta files -> data/download/raw
# 2. preprocess each to parquet, with its labels in a .meta.json                 -> data/download/processed
# 3. consolidate per round and wave: <series>_<wave>.parquet and .meta.json      -> data/download/consolidated
# 4. the same as Stata, with the variable and value labels applied: <series>_<wave>.dta
#
# Needs your personal API key in GGP_API_KEY (see the README). Every file is checked against its SHA-256.
# Work already done is kept.
# Progress is logged in <data_dir>/ggpclient.log. Exits with 1 if any step failed for any file.
library(ggpclient)
library(dplyr)

data_dir <- commandArgs(trailingOnly = TRUE)[1]
p <- ggp_client(if (is.na(data_dir)) "data" else data_dir, concurrency = 2) # syncs the catalogue

steps <- list(
  download = p |> ggp_download(project = "ggs", ext = "dta"), # project GGS is rounds 1 and 2
  preprocess = p |> ggp_preprocess(), # the files ggp_download() chose
  consolidate = p |> ggp_consolidate(),
  stata = p |> ggp_stata()
)
for (step in steps) print(step)

quit(status = as.integer(any(vapply(steps, \(s) nrow(s$failed) > 0, logical(1)))))


dir = file.path('data', 'download', 'consolidated')
file = file.path(dir, 'ggs-i_w1.parquet')

meta = ggp_meta(file)
cols = names(meta$column_labels)[1:25]

df = ggp_read(file) |>
  select(where(~ !all(is.na(.x)))) |>
  select(cols) |>
  sample_n(400) |> head(10)

