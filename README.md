# ggpclient

Download data from the [GGP data API](https://www.ggp-i.org/api/v1/docs) (Generations and Gender Programme): GGS rounds
1 and 2, FFS and the teaching datasets. It indexes the catalogue, downloads, verifies and unpacks the files, converts
them to parquet with their labels, and stacks the countries of each round and wave into one dataset.

Documentation: **https://jossl95.github.io/ggpclientR/** (source in [`docs/`](docs/), built with Quarto:
`Rscript docs/_reference.R`, which needs pkgdown, then `quarto render docs`).

This is the R version. The Python package [ggp_client](https://github.com/jossl95/ggp_client)
([docs](https://jossl95.github.io/ggp_client/)) does the same steps, with the same folders and the same files. No Python
needed.

## Getting started

```r
# install.packages("pak"); pak::pak("jossl95/ggpclientR")
library(ggpclient)

p <- ggp_client()                             # syncs the API's catalogue into data/catalogue.sqlite
ggp_rows(p, project = "ggs", round = 2)       # what is there: one row per file (the same filters work everywhere)
```

Downloading needs your personal API key: create one on the portal under your account
([API keys](https://www.ggp-i.org/form/account/api-keys/)) and put it in the `GGP_API_KEY` environment variable, for
example in `~/.Renviron` (`usethis::edit_r_environ()` opens it):

```
GGP_API_KEY=...
```

A `.env` file with that line in your working directory works too; keep it out of git.

`ggp_sync()` works without a key and lists the public catalogue. `ggp_sync()` lists every file; only those your key may download (the API's `can_download`: you have an approved data
agreement for it) are in `ggp_rows()` and downloaded. The others are named in a warning when `ggp_download()` chooses them.
Each successful sync makes the catalogue a current mirror of the API: entries no longer returned are removed, while
files already downloaded stay on disk. A failed, empty, or unusable response leaves the existing catalogue unchanged.
Every file is downloaded through its checksum-pinned
link (`/api/v1/files/<id>/download?sha256=...`) and checked against that SHA-256, so a file that changed on the server
fails instead of silently replacing your data. The key is never stored or logged; keep it out of scripts.

## Use case: GGS-II in Stata format, consolidated to parquet

```r
library(ggpclient)

p <- ggp_client()                # syncs the catalogue
p |> ggp_download(project = "ggs", round = 2, ext = "dta")  # every GGS-II country, .dta only: done, skipped, failed
p |> ggp_preprocess()            # the files ggp_download() chose: each to parquet + meta.json
p |> ggp_consolidate()           # one parquet per wave, all countries stacked
```

Each step returns a result that prints as `download: 5 done, 2 skipped, 0 failed`, with the failures listed.
Result, in `data/`:

```
download/raw/ggs-ii/w1/at/ggs2_w1_at_v1.1.dta                as downloaded, named after the dataset
download/processed/ggs-ii/w1/at/ggs2_w1_at_v1.1.parquet      one file as parquet
download/processed/ggs-ii/w1/at/ggs2_w1_at_v1.1.meta.json    its labels
download/consolidated/ggs-ii_w1.parquet                                         all countries of wave 1
download/consolidated/ggs-ii_w1.meta.json                                       their harmonized labels
```

GGS-II wave 1 is 185,660 rows of 20 countries and 4,001 variables. The columns `ggp_country`, `ggp_round`,
`ggp_wave`, `ggp_version` and `ggp_file` say where each row came from. Country-specific variables (named after the GGP
country number, such as `aut01a_2101` for Austria) are left out of the consolidated file, but kept in the per-country
files. `p |> ggp_stata()` also writes each consolidated dataset as a labelled Stata file (`ggs-ii_w1.dta`);
`Rscript download_ggs.R` does all of this for both GGS rounds.

## Labels (meta.json)

The parquet files hold the codes, with lower-case variable names (the raw downloads keep the portal's). Their
labels, as haven reads them from the `.dta` and `.sav` files, are in the `.meta.json` next to them; `ggp_label()` puts
them back on the data:

```r
path <- "data/download/consolidated/ggs-ii_w1.parquet"
df <- ggp_read(path, col_select = c("ggp_country", "dem01"))
df <- ggp_label(df, ggp_meta(path))   # haven labelled columns
attr(df$dem01, "label")               # "Gender"
haven::as_factor(df$dem01)            # the labels instead of the codes
ggp_meta(path)$value_labels$dem01     # list(`1` = "Male", `2` = "Female", ...)
```

The consolidated labels are harmonized over the countries, each country voting once:

- every variable has one label: the one most countries use;
- every value has exactly one label: the one more than half of the countries use (ISO 203 is "Czechia", not "Czech
  Republic"); if there is no majority, all labels joined into one, most used first (`region` 1:
  "East Austria / East Midlands / Pannonian Croatia / ..."). Several values may share a label;
- codes are never changed;
- `original_labels` lists, for every value countries label differently, each wording and the files that use it.

## Citations

The GGP asks you to cite every dataset you use, by country, wave and version. `ggp_cite(p)` reads the citations on the
[citation guidelines page](https://www.ggp-i.org/data/citation-guidelines/) and returns the datasets you downloaded,
each with its `citation`; it takes the usual filters. They are kept in the catalogue, so `ggp_rows()` has them too. The
page lists GGS-II only, and not every release. The page also has the acknowledgement and funding texts to add to a
publication.

```r
ggp_cite(p)[c("stem", "citation", "colectica_url")]
```

- A citation without a DOI gets the one registered on [DataCite](https://datacite.org), if there is one.
- A release that is not on the page gets a citation in the same format, made from DataCite and the study description on
  the dataset's own GGP page. It is in the column `generated_citation` too. The authors are the creators of the study on
  Colectica, as of December 2026 (`inst/extdata/authors.csv`). Studies without creators there (FFS, the pilots and a few
  others) have the programme as author, and the year is "n.d." if it is not known. Check it before you publish.
- `colectica_url` is the study on the [Colectica portal](https://ggp.colectica.org), for every dataset, downloaded or
  not. The GGP links no study for FFS, the pilots and a few others.

The first run reads the page of every dataset and takes a minute; later runs read those of new releases only
(`ggp_client(force = TRUE)`: all).

## Reading data: labelled, rds, background steps

- `ggp_read("file.dta")` (also `.sav` and `.rds`) uses haven and returns labelled columns; `labelled = FALSE` gives the
  codes. `.rds` files are datafiles like dta and sav (`ext = "rds"`), also when compressed on their own as `data.rds.7z`.
- `ggp_download()`, `ggp_preprocess()`, `ggp_consolidate()` and `ggp_stata()` take `async = TRUE`: they run in a
  background R process (mirai) and return at once. `m <- p |> ggp_preprocess(async = TRUE)`, then `m[]` waits for the
  result. The installed package is what runs in the background.

## Other data

- **FFS** comes as fixed-width `.dat` with SPSS syntax (`.sps`) and frequency tables (`.tbl`), kept in
  `download/raw/ffs/<cc>/`. The download also converts it, with labels, to
  `download/processed/ffs/<cc>/converted_data_<dataset-stem>.dta` (`ext = "sav"` for `.sav`). Versioned releases use
  distinct converted files. In SPSS you can run the `.sps` itself. One dataset by hand:
  `ggp_convert_ffs("AUSTRIA.SPS", ext = "dta")`.
- **Versions**: the newest release of a dataset is the dataset itself (`ggs2-at-wave1`); older releases are listed as
  `ggs2-at-wave1-v1-0` and selected with `all_versions = TRUE`. `catalogue.sqlite` keeps each file's download link and
  `sha256`: save them with your analysis to document exactly which bytes you used.
- **Filters** (`project`, `round`, `wave`, `country`, `ids`, `all_versions`) are arguments of the steps. They become
  the client's choice, which the next steps work on; before any choice, `ggp_preprocess()` and `ggp_consolidate()`
  work on everything already downloaded, and `ggp_download()` asks you to choose (or `all = TRUE`). Look first with
  `ggp_rows(p, ...)`: it shows what filters select without choosing them.

## Good to know

- Nothing is downloaded or written twice: existing files are kept. `ggp_client(force = TRUE)` redoes everything,
  and replaces datafiles saved earlier under an uppercase name. A consolidated file is rebuilt by itself when its
  countries or input files change.
- Every step is logged to `data/ggpclient.log`; `options(ggpclient.verbose = TRUE)` shows every line on screen. The
  API key never is logged.
- The API allows 60 downloads a minute; a download that hits the limit waits and is tried again.
- Archive extraction is limited to 8 GiB per member and 32 GiB in total across nested archives. For a known larger
  archive, raise `options(ggpclient.max_member_bytes = ..., ggpclient.max_total_bytes = ...)` explicitly.
- Downloading, unpacking, preprocessing and the Stata export run in background R processes (mirai), `concurrency` at a
  time, also on Windows. They stay for the next step; `ggp_stop_workers()` ends them. Each worker downloads a file and
  unpacks it at once. The package must be installed (not just loaded with `devtools::load_all()`): the workers load it.
- Consolidating streams the files into one parquet file: with DuckDB for waves up to about 4 GB, with arrow (one file at
  a time, about 2.5 GB at most) for wider ones such as GGS-II wave 1. `ggp_read(path, lazy = TRUE)` opens a big parquet file as an arrow
  dataset for dplyr, without reading it.
- A catalogue made by version 0.2 (from the portal's web pages) works on: run `ggp_sync()` once to add the checksums.
  `data/.session.json` from the old e-mailed login is no longer used and can be deleted.
- Three GGS-I files (Australia waves 1 and 2, Norway wave 1) gave "404 Not Found" on the old portal itself.
- GGS-II Belarus wave 1 comes in English and Russian: it is in the consolidated file twice. Filter on `ggp_file`.
- Labelled Stata files are large (GGS-II wave 1: 3.3 GB, against 36 MB as parquet); `compress` in Stata helps.
- Some GGS files have broken text encoding in their labels; they are read as latin1, as their `.sav` versions are.

Run the tests with `devtools::test()`.
