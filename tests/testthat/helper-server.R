# A fake GGP data API, served by webfakes on localhost. Its answers are synthetic, shaped like the live /api/v1 (its
# OpenAPI schema), and hold the same files as the Python package's tests.

KEY <- "k3y-s3cr3t" # the tests' API key: must never appear in a log, a file or an error

AT_ZIP <- make_zip(list("Data/AT_w1.dta" = "dta", "Data/AT_w1.sav" = "sav", "Docs/Codebook.pdf" = "pdf"))
FFS_ZIP <- make_zip(list("USA2.DAT" = FFS_DAT, "USA2.SPS" = FFS_SPS,
                         "USA.TBL" = "TABLE 4 BY IND01$01\r\nincome US$ 100\r\n", "Docs/readme.txt" = "r"))

# the files of the API's catalogue: id, dataset_id, collection, country, wave, version, filename
FILES <- list(
  list(95L, "ggs2-at-wave1", "ggs2", "AT", "wave1", "1.1", "ggs2-at-wave1-v1-1.zip"),
  list(41L, "ggs2-at-wave1", "ggs2", "AT", "wave1", "1.0", "ggs2-at-wave1-v1-0.zip"), # an older release
  list(96L, "ggs2-nl-wave1", "ggs2", "NL", "wave1", "2.0", "ggs2-nl-wave1-v2-0.zip"), # agreement not signed: 403
  list(7L, "ffs-us-thefamilyandfertilitysurvey", "ffs", "US", "thefamilyandfertilitysurvey", "",
       "ffs-us-thefamilyandfertilitysurvey-ffs-usa.zip"), # FFS has no version
  list(117L, "teaching-xt-starter", "teaching", "XT", "starter", "1.0", "part1.zip"), # one release, two files
  list(150L, "teaching-xt-starter", "teaching", "XT", "starter", "1.0", "part2.zip"),
  list(99L, "ggs2-fr-wave1", "ggs2", "FR", "wave1", "1.0", "ggs2-fr-wave1-v1-0.zip"), # awaiting verification
  list(98L, "../evil", "ggs2", "XX", "wave1", "1.0", "evil.zip") # an id that is no folder name
)

file_content <- function(id, at_zip = AT_ZIP) {
  bytes(switch(as.character(id), "95" = at_zip, "41" = make_zip(list("x.dta" = "old")), "96" = raw(), "7" = FFS_ZIP,
               "117" = make_zip(list("x.dta" = "d")), "150" = make_zip(list("x.dta" = "e")), "x"))
}

sha256_of <- function(x) sha256_hex(bytes(x))

api_files <- function(at_zip = AT_ZIP) {
  lapply(FILES, \(f) {
    h <- sha256_of(file_content(f[[1]], at_zip))
    list(id = f[[1]], dataset_id = f[[2]], collection = f[[3]], country = f[[4]], wave = f[[5]], version = f[[6]],
         filename = f[[7]], sha256 = h,
         download_url = if (f[[1]] == 99L) NULL else sprintf("/api/v1/files/%d/download?sha256=%s", f[[1]], h),
         can_download = f[[1]] != 96L)
  })
}

# runs in the server process: base R only. locals$mode switches 95 to a misbehaving server for the retry tests.
api_handler <- function(req, res) {
  json <- function(status, detail) {
    res$set_status(status)$set_header("content-type", "application/json")$send(
      paste0('{"detail": "', detail, '"}'))
  }
  locals <- req$app$locals
  auth <- req$get_header("authorization")
  if (!is.null(auth) && !identical(auth, paste("Bearer", locals$key))) {
    return(json(401L, "Invalid or expired API key."))
  }
  path <- req$path
  if (path == "/api/v1/files") { # without a key every file is listed, as the public catalogue, but none may be downloaded
    return(res$set_header("content-type", "application/json")$send(
      if (is.null(auth)) locals$files_json_public else locals$files_json))
  }
  if (!is.null(locals$pages[[path]])) { # a dataset's page on the website: the key goes to the API only
    return(if (is.null(auth)) res$send(locals$pages[[path]]) else json(500L, "the key was sent"))
  }
  id <- sub("^/api/v1/files/([0-9]+)/download$", "\\1", path)
  f <- locals$downloads[[id]]
  if (identical(id, path) || is.null(f)) {
    return(json(404L, "Not found."))
  }
  if (is.null(auth)) {
    return(json(401L, "A personal API key is required."))
  }
  if (id == "95" && !is.null(locals$mode)) {
    locals$calls <- locals$calls + 1L
    if (locals$mode == "flaky" && locals$calls == 1L) {
      return(res$set_status(429L)$set_header("retry-after", "0")$send("Too many downloads."))
    }
    if (locals$mode == "damaged" || (locals$mode == "flaky" && locals$calls == 2L)) {
      return(res$set_header("content-type", "application/octet-stream")$send(f$body[1:20])) # cut short
    }
    if (locals$mode == "changed") {
      return(json(409L, "The file has changed."))
    }
  }
  if (!identical(req$query$sha256, f$sha256)) {
    return(json(409L, "The file has changed."))
  }
  if (id == "96") {
    return(json(403L, "Sign the data agreement for this dataset first."))
  }
  res$set_header("content-type", "application/octet-stream")
  if (id == "95") res$set_header("content-disposition", 'attachment; filename="AT_w1.zip"')
  res$send(f$body)
}
environment(api_handler) <- baseenv()

start_api <- function(env, at_zip = AT_ZIP, mode = NULL) {
  app <- webfakes::new_app()
  app$locals$key <- KEY
  app$locals$files_json <- as.character(jsonlite::toJSON(api_files(at_zip), auto_unbox = TRUE, null = "null"))
  app$locals$files_json_public <- as.character(jsonlite::toJSON(
    lapply(api_files(at_zip), \(e) utils::modifyList(e, list(can_download = FALSE))), auto_unbox = TRUE, null = "null"))
  app$locals$downloads <- stats::setNames(lapply(FILES, \(f) {
    body <- file_content(f[[1]], at_zip)
    list(body = body, sha256 = sha256_of(body))
  }), vapply(FILES, \(f) as.character(f[[1]]), ""))
  study_page <- \(version, link = "") paste0(
    "<h1 class='x'>Austria &ndash; Wave 1 <span>v", version, "</span></h1>", link, "<dl><dt>Title</dt> <dd><p>Generations and ",
    "Gender Survey</p></dd> <dt>Data Collection Date</dt> <dd>Monday, October 31, 2022 - Sunday, March 12, 2023</dd></dl>")
  app$locals$pages <- list(
    "/dataset/ggs2-at-wave1/" = study_page("1.1", paste0('<a href="https://ggp.colectica.org/item/int.ggp/abc">',
                                                         "Explore Dataset on Colectica</a>")),
    "/dataset/ggs2-at-wave1-v1-0/" = study_page("1.0")) # no link: the study of the other release
  app$locals$mode <- mode
  app$locals$calls <- 0L
  app$use(api_handler)
  webfakes::local_app_process(app, .local_envir = env)
}

shared_api <- local({
  server <- NULL
  function() {
    if (is.null(server)) server <<- start_api(testthat::teardown_env())
    server
  }
})

# the tests talk to the fake API (the shared one, or a private one whose AT download is at_zip, or that misbehaves as
# `mode` says); no proxy for localhost; the environment holds no key unless a test sets one
local_api <- function(env = parent.frame(), at_zip = NULL, mode = NULL) {
  skip_if_not_installed("webfakes")
  server <- if (is.null(at_zip) && is.null(mode)) shared_api() else start_api(env, at_zip %||% AT_ZIP, mode)
  withr::local_options(ggpclient.base = sub("/$", "", server$url()), ggpclient.retry_wait = 0, .local_envir = env)
  withr::local_envvar(NO_PROXY = "127.0.0.1,localhost", no_proxy = "127.0.0.1,localhost", GGP_API_KEY = NA,
                      .local_envir = env)
  server
}
