# ggpclient (unreleased)

* `ggp_cite()` reads the citations on the GGP citation guidelines page and links them to the downloaded datasets by
  round, wave, country and version. They are stored in the new `citation` table of the catalogue, which the Python
  package shares.
* Citations without a DOI get the one on DataCite. Releases without a citation get a generated one
  (`generated_citation`), from DataCite and the study description on the dataset's GGP page, with the study's creators
  on Colectica as authors (`inst/extdata/authors.csv`).
* `ggp_cite()` links every dataset to its study on Colectica (`colectica_url`) and fills `title`, `country_name`,
  `collected_from` and `collected_to`. `ggp_sync()` keeps them while the release is the same.
* The website has a page per function, made from the help pages, with the same sections as those of the Python package.
* httr2 1.1.0 or later is needed.

# ggpclient 0.5.0

* A successful `ggp_sync()` is now a transactional current mirror of the usable API response. Datasets and file rows
  no longer returned by the API are removed from SQLite, while downloaded files stay on disk. Failed, empty, or
  unusable responses leave the existing catalogue unchanged.
* HTTP requests now derive their `User-Agent` from the package version instead of a hardcoded value.
* Licensed SAV, DTA, CSV, Parquet, DAT, SPS, and TBL files are ignored case-insensitively wherever a custom `data_dir`
  places them inside the repository. The small FFS test fixtures remain tracked.
* The package maintainer address now matches the repository configuration.
* The README checksum sentence and `labels` typo were corrected, and the catalogue-mirror behavior is documented in
  the README, getting-started guide, and function reference.
* Regression tests cover catalogue pruning, the empty-input safeguard, transactional synchronization, downloaded-file
  preservation, rejected API responses, and the version-derived `User-Agent`.
* Download results are recorded as each worker finishes instead of waiting for the slowest file in a batch.
* Archive extraction now enforces per-member and shared nested-expansion limits. Datafiles with identical names in
  different archive folders receive deterministic parent-path suffixes; unresolved destination collisions fail before
  files are moved.
* FFS conversions include the dataset stem in their filenames, keeping releases separate, with a fallback for legacy
  `converted_data.<ext>` files. File discovery no longer treats a versioned dataset as part of an unversioned one.

# ggpclient 0.4.0

* `ggp_client()` syncs the catalogue when it is made (`auto_sync = FALSE`: not). If the API cannot be reached, the
  catalogue on disk is used, with a warning; a key the API refuses is an error. `ggp_sync()` refreshes it later.
* The filters (`project`, `round`, `wave`, `country`, `ids`, `all_versions`) moved from `ggp_client()` to the steps:
  `p |> ggp_download(project = "ggs", round = 2, ext = "dta")`. Filters become the client's choice, which the next steps
  work on, so `p |> ggp_preprocess()` after that download preprocesses GGS-II. Before any choice, `ggp_preprocess()`,
  `ggp_consolidate()` and `ggp_stata()` work on everything already downloaded, and `ggp_download()` is an error unless
  you choose or pass `all = TRUE`. `ggp_rows(p, ...)` shows what filters select without choosing them. Scripts that
  passed filters to `ggp_client()` need to pass them to the first step instead.
* Background steps (`async = TRUE`) get their rows from the client and do not sync again.

* The API key is also read from a `.env` file (`GGP_API_KEY=...`) in the working directory when `GGP_API_KEY` is not
  set.
* Files the API marks `can_download: false` (no API key, or no approved data agreement) are left out of `ggp_rows()`
  and the downloads, and named in a warning after `ggp_sync()`, instead of each failing with HTTP 401 or 403. The
  catalogue gains `file.can_download`. A 403 says to request access on the portal.
* Project, country and wave come from the API's `collection`, `country` and `wave` instead of the dataset id. The
  Harmonized Histories and Additional Datasets are indexed as projects `HH` and `ADDITIONAL` (`download/raw/hh/part1`,
  `download/raw/additional/nkps`); GGS-I countries without a code get the id's stand-in (`ggs-i/w1/country-10`). Their
  folders change at the next `ggp_sync()` (files downloaded before stay where they are); other datasets keep theirs.

# ggpclient 0.3.0

* The catalogue and the downloads come from the GGP data API (`/api/v1`). `ggp_sync()` reads the file list in one
  request: every release of every dataset, with its SHA-256. The newest release is the dataset (`ggs2-at-wave1`),
  older ones get their version (`ggs2-at-wave1-v1-0`).
* Downloads use your personal API key, from `GGP_API_KEY` or `ggp_client(api_key = )`, and the checksum-pinned link
  (`/api/v1/files/<id>/download?sha256=...`); each file is checked against its SHA-256 before it is unpacked. A file
  that changed on the server is refused (HTTP 409); a rate limit (HTTP 429) waits and tries again.
* `ggp_login()`, the e-mailed access link and `.session.json` are gone. The catalogue gains `file.sha256`; rows from an
  older catalogue are downloadable again after one `ggp_sync()`.
* The Harmonized Histories and Additional Datasets, which only the portal's logged-in page listed, are not indexed
  until the API lists them. Titles, collection dates, Colectica links and sizes are no longer filled in.
* No longer needs askpass, curl or xml2; needs openssl (already used by httr2).

# ggpclient 0.2.0

* Datafiles are saved in the country folder, named after their dataset: `download/raw/ggs-ii/w1/at/ggs2_w1_at_v1.1.dta`
  (and `processed/` likewise); documents go into a folder of that name. A wave that adds a name to a wave or the pilot
  gets a folder in it: `w2pilot` is `w2/pilot`, `pilotfollowup` is `pilot/followup`. Downloads in the old layout are
  still read.
* Variable names are lower case in everything written after a download (parquet, `meta.json`, FFS conversions,
  consolidated files); the raw downloads keep the portal's names.
* `ggp_label()` puts variable and value labels on a data frame; `ggp_meta()` also reads a parquet's `meta.json`.
* Country-specific variables: the file's own `country` variable is used before the table, as in the Python package.
* Downloads are tried again after a dropped connection, and finished downloads are recorded per batch.
* The login writes the cookie jar itself: a cookie jar written late by curl could overwrite the session.

# ggpclient 0.1.0

* Parquet is read and written with arrow. Consolidation uses DuckDB (`UNION ALL BY NAME`) for waves that fit in its memory
  and arrow, file by file, for wider ones (GGS-II wave 1: about 2.5 GB at most). `ggp_read(lazy = TRUE)` returns an arrow
  dataset.
* The login is one file, `.session.json`, shared with the Python package; curl's cookie jar is rebuilt from it.
* Background processes stay for the next step (`ggp_stop_workers()` ends them).
* Shared test fixtures with the Python package (`tests/testthat/fixtures`), checked in CI.
* A Quarto website (`docs/`), published to GitHub Pages.
* All concurrency is mirai (also on Windows): a download and its unpacking are one job, so archives do not pile up.
* Every client logs to its own file.

* First version: an R-native version of the Python package ggp_client. Sync, login, download, preprocess to parquet with
  `meta.json`, consolidate per round and wave with harmonized labels, Stata export, FFS conversion.
* Checked against the Python package on the live catalogue and on the 69 GGS files of both rounds: same rows, columns and
  labels.
* dta, sav and rds are read with haven and keep their labels (`labelled = TRUE`); rds is a datafile type, also as `.rds.7z`.
* `async = TRUE` on the download, preprocess, consolidate and Stata steps (mirai).
