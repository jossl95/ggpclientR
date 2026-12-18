# Unpack downloaded archives: keep the datafiles asked for, mirror nested archives as nested folders.

DATA_EXT <- c("dta", "sav", "rds", "csv")
ARCHIVE_EXT <- c("zip", "7z") # the portal serves both, and some ".7z" files are really zips: content decides
MAX_DEPTH <- 5
MAX_MEMBER_BYTES <- 8 * 1024^3
MAX_TOTAL_BYTES <- 32 * 1024^3

extract_budget <- function() {
  e <- new.env(parent = emptyenv())
  e$used <- 0
  e$member_limit <- getOption("ggpclient.max_member_bytes", MAX_MEMBER_BYTES)
  e$total_limit <- getOption("ggpclient.max_total_bytes", MAX_TOTAL_BYTES)
  e
}

check_declared_size <- function(budget, name, size) {
  if (!is.na(size) && size > budget$member_limit) {
    cli::cli_abort("archive member {.file {name}} exceeds the extraction limit ({size} bytes)", class = "ggp_error")
  }
  if (!is.na(size) && budget$used + size > budget$total_limit) {
    cli::cli_abort("archive extraction exceeds the total limit at {.file {name}}", class = "ggp_error")
  }
}

#' One extension, several, or NULL for all datafile types; any case, with or without a dot
#' @noRd
norm_ext <- function(ext) {
  ext <- unlist(ext)
  if (!length(ext)) {
    return(setdiff(DATA_EXT, "rds")) # rds only when asked for: a new default would fetch every file again
  }
  unique(tolower(sub("^\\.", "", as.character(ext))))
}

#' Keep the requested datafiles; with metadata also everything that is not a datafile type
#' @noRd
wanted <- function(suffix, ext, metadata) suffix %in% ext || (metadata && !suffix %in% DATA_EXT)

suffix_of <- function(name) tolower(tools::file_ext(name))

# datafiles (dta, sav, csv) are saved in lower case, like the folders; documents keep their names
datafile_name <- function(name) if (suffix_of(name) %in% DATA_EXT) tolower(name) else name

#' Delete the files next to target that differ from it only in case: the old names of a datafile
#' @noRd
drop_case_variants <- function(target) {
  if (dir.exists(dirname(target))) {
    same <- list.files(dirname(target), all.files = TRUE, no.. = TRUE)
    same <- same[tolower(same) == tolower(basename(target)) & same != basename(target)]
    unlink(file.path(dirname(target), same))
  }
  invisible()
}

#' An archive member path as folder and file parts, or NULL if it could escape the target folder
#' @noRd
member_parts <- function(name) {
  name <- posix(name)
  parts <- strsplit(name, "/", fixed = TRUE)[[1]]
  if (startsWith(name, "/") || ".." %in% parts || grepl(":", parts[1] %||% "", fixed = TRUE)) {
    return(NULL)
  }
  parts <- parts[nzchar(parts)]
  if (!length(parts) || "__MACOSX" %in% parts || startsWith(parts[length(parts)], "._")) {
    return(NULL)
  }
  parts
}

is_archive <- function(path) {
  magic <- readBin(path, "raw", 6)
  identical(magic[1:2], as.raw(c(0x50, 0x4b))) || identical(magic, as.raw(c(0x37, 0x7a, 0xbc, 0xaf, 0x27, 0x1c)))
}

# member i of the archive, written whole or not at all; declared and streamed sizes both count
write_member <- function(path, i, target, budget, name, declared = NA_real_) {
  check_declared_size(budget, name, declared)
  atomic(target, \(part) {
    src <- archive::archive_read(path, file = i)
    open(src, "rb")
    on.exit(close(src), add = TRUE)
    out <- file(part, "wb")
    on.exit(close(out), add = TRUE, after = FALSE)
    member_size <- 0
    repeat {
      chunk <- readBin(src, "raw", 2^20)
      if (!length(chunk)) break
      member_size <- member_size + length(chunk)
      if (member_size > budget$member_limit) {
        cli::cli_abort("archive member {.file {name}} exceeds the extraction limit while writing",
                       class = "ggp_error")
      }
      if (budget$used + length(chunk) > budget$total_limit) {
        cli::cli_abort("archive extraction exceeds the total limit at {.file {name}}", class = "ggp_error")
      }
      writeBin(chunk, out)
      budget$used <- budget$used + length(chunk)
    }
  })
}

#' Extract the wanted members of the archive at path into dest; a nested archive becomes a folder named after it
#'
#' Folder and datafile names are lowercased, other file names are kept. A file that already exists is left as it
#' is unless force, which also removes the same datafile saved under an old, differently cased name. Returns
#' the number of matching files (written or already there).
#' @noRd
unpack <- function(path, dest, ext, metadata, force = FALSE, depth = 0, budget = NULL) {
  budget <- budget %||% extract_budget()
  n <- 0L
  members <- archive::archive(path)
  for (i in seq_len(nrow(members))) {
    parts <- if (endsWith(members$path[i], "/")) NULL else member_parts(members$path[i])
    if (is.null(parts)) next
    fname <- parts[length(parts)]
    folder <- do.call(file.path, as.list(c(dest, tolower(parts[-length(parts)]))))
    suffix <- suffix_of(fname)
    if (suffix %in% ARCHIVE_EXT && depth < MAX_DEPTH) {
      inner <- tempfile()
      write_member(path, i, inner, budget, members$path[i], as.numeric(members$size[i]))
      if (is_archive(inner)) {
        n <- n + tryCatch(
          unpack(inner, file.path(folder, tolower(tools::file_path_sans_ext(fname))), ext, metadata, force,
                 depth + 1, budget),
          finally = unlink(inner)
        )
        next
      }
      unlink(inner)
    }
    if (wanted(suffix, ext, metadata)) {
      target <- file.path(folder, datafile_name(fname))
      if (force || !file.exists(target)) {
        dir.create(folder, recursive = TRUE, showWarnings = FALSE)
        if (force && suffix %in% DATA_EXT) drop_case_variants(target)
        write_member(path, i, target, budget, members$path[i], as.numeric(members$size[i]))
      }
      n <- n + 1L
    }
  }
  n
}

#' Unpack a downloaded file: a zip or 7z is extracted, anything else is kept if it matches
#' @noRd
unpack_file <- function(path, name, dest, ext, metadata, force = FALSE) {
  if (is_archive(path)) {
    return(unpack(path, dest, ext, metadata, force))
  }
  parts <- member_parts(name)
  fname <- if (is.null(parts)) "download" else datafile_name(parts[length(parts)])
  if (!wanted(suffix_of(fname), ext, metadata)) {
    return(0L)
  }
  target <- file.path(dest, fname)
  if (force || !file.exists(target)) {
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    if (force) drop_case_variants(target)
    atomic(target, \(part) file.copy(path, part, overwrite = TRUE))
  }
  1L
}

#' Move what was unpacked in tmp: datafiles into dest, named after the dataset (<stem>.dta, or <stem>_<name>.dta when
#' there are several of one type), and the other files (documents) into docs, keeping their paths
#'
#' A file that already exists is kept unless force.
#' @noRd
place <- function(tmp, dest, stem, docs, force = FALSE) {
  files <- sort(list.files(tmp, recursive = TRUE, full.names = TRUE, all.files = TRUE, no.. = TRUE))
  suffix <- file_type(files)
  count <- table(suffix)
  rel <- substring(files, nchar(tmp) + 2L)
  target <- vapply(seq_along(files), \(i) if (suffix[i] %in% DATA_FILES) {
    file.path(dest, if (count[[suffix[i]]] == 1) paste0(stem, suffix[i]) else
      paste0(stem, "_", tolower(tools::file_path_sans_ext(basename(rel[i]))), suffix[i]))
  } else {
    file.path(docs, rel[i])
  }, character(1))

  keys <- tolower(posix(target))
  collisions <- unique(keys[duplicated(keys)])
  for (key in collisions) {
    idx <- which(keys == key & suffix %in% DATA_FILES)
    for (i in idx) {
      parent <- posix(dirname(rel[i]))
      tag <- if (parent == ".") "root" else trimws(gsub("[^a-z0-9]+", "_", tolower(parent)), whitespace = "_")
      target[i] <- file.path(dest, paste0(stem, "_", tolower(tools::file_path_sans_ext(basename(rel[i]))),
                                          "_", tag, suffix[i]))
    }
  }
  keys <- tolower(posix(target))
  dup <- which(duplicated(keys))
  if (length(dup)) {
    first <- match(keys[dup[1]], keys)
    cli::cli_abort("archive members {.file {rel[first]}} and {.file {rel[dup[1]]}} map to the same destination",
                   class = "ggp_error")
  }

  for (i in seq_along(files)) {
    if (force || !file.exists(target[i])) {
      dir.create(dirname(target[i]), recursive = TRUE, showWarnings = FALSE)
      if (!file.rename(files[i], target[i])) cli::cli_abort("cannot move extracted file to {.file {target[i]}}")
    }
  }
}

#' Unpack a download into dest, the country folder: datafiles as <stem>.<ext>, documents in dest/<stem>/
#'
#' Returns the number of matching files; with none, nothing is written.
#' @noRd
unpack_dataset <- function(path, name, dest, stem, ext, metadata, force = FALSE) {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(".unpack-", tmpdir = dirname(dest))
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  n <- unpack_file(path, name, tmp, ext, metadata, force = TRUE)
  place(tmp, dest, stem, file.path(dest, stem), force)
  n
}
