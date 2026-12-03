# om_storage.R ----
# where the public bucket is read and how it is written: the ONE place of this repo that names the storage host.
# the bucket is Cloudflare R2 behind the storage Worker, https://storage.oceanmetrics.io/<key>; the AWS S3 bucket it
# replaced is read-only and will be deleted, so nothing here (or in a notebook) fetches from it.
# sourced by the notebooks and by tests/testthat (before R/eov_share.R, whose defaults call om_storage_url()).
# the python and typescript twins are om_extract.storage and @oceanmetrics/catalog/storage; this file holds only what
# the notebooks need: the host, a url builder, the read-time rebase of old urls, and the path of the one publisher.

# host ----

# the public host of the bucket (the storage Worker over R2)
OM_STORAGE_HOST <- "https://storage.oceanmetrics.io"

# the forms the retired S3 bucket answered on: only ever the FROM side of om_storage_rebase(), never fetched.
# published data written before the cutover still carries them (e.g. the 18,697 cog_url rows of the
# aquamaps_native registry), so a reader rebases them at read time. tests/testthat/test-no_s3.R allows the S3 names
# on these five lines alone.
OM_STORAGE_LEGACY <- c(
  "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public",   # path-style, what the pipelines wrote
  "https://s3.amazonaws.com/oceanmetrics.io-public",             # path-style, no region
  "https://oceanmetrics.io-public.s3.us-east-1.amazonaws.com",   # virtual-hosted style
  "https://oceanmetrics.io-public.s3.amazonaws.com",             # virtual-hosted style, no region
  "s3://oceanmetrics.io-public")                                 # the uri of the aws cli, arrow and duckdb

# urls ----

#' URL of a key on the storage host
#'
#' @param key object key or prefix, e.g. `atlas/aquamaps_eov` or `atlas/aquamaps_eov/collection.json`; leading
#'   slashes are dropped, the rest is used as given (a prefix keeps its trailing slash)
#' @param host the storage host (default [OM_STORAGE_HOST])
#' @return character vector, one URL per key
om_storage_url <- function(key, host = OM_STORAGE_HOST) {
  stopifnot(is.character(key), length(host) == 1, grepl("^https://[^/?#[:space:]]+", host))
  paste0(sub("/+$", "", host), "/", sub("^/+", "", key))
}

#' Rebase URLs of the retired S3 bucket to the storage host
#'
#' For readers of URLs written INSIDE published data (a registry Parquet, a STAC href): the object keys are the same
#' on both stores, so only the host part changes. Every form in [OM_STORAGE_LEGACY] is rewritten wherever it occurs in
#' a string; the key, query and fragment are kept. A URL of another bucket or host, a relative href, `NA` and a URL
#' already on the storage host are returned unchanged, so it is safe to apply to every row, old or new.
#'
#' @param x character vector (URLs, or text that contains URLs)
#' @param host the storage host (default [OM_STORAGE_HOST])
#' @return `x` with the legacy hosts replaced
om_storage_rebase <- function(x, host = OM_STORAGE_HOST) {
  stopifnot(is.character(x) || all(is.na(x)), length(host) == 1)
  esc <- gsub("([.\\\\+*?^$(){}|\\[\\]])", "\\\\\\1", OM_STORAGE_LEGACY, perl = T)
  # a host ends at a path, a query, a fragment, a quote, a bracket, whitespace or the end: a bucket whose name
  # only begins with ours is another bucket and is left alone
  pat <- paste0("(?:", paste(esc, collapse = "|"), ")(?=[/?#\"'\\s)<>\\]\\\\]|$)")
  out <- gsub(pat, sub("/+$", "", host), x, perl = T)
  out[is.na(x)] <- NA
  out
}

# publish ----

#' om-publish.sh, the one publisher of the bucket
#'
#' `oceanmetrics/platform` `scripts/om-publish.sh`: `OM_PUBLISH`, else a platform checkout beside this repo, else
#' `~/Github/oceanmetrics/platform`. It writes the stores `OM_STORE` names (`r2` once S3 is frozen), is a dry run unless
#' `--really` is given and never deletes. No notebook calls the aws cli or an S3 client package itself.
#'
#' @return the absolute path; stops when the script is not found
om_publish_path <- function() {
  env  <- Sys.getenv("OM_PUBLISH")
  cand <- c(if (nzchar(env)) env, "../platform/scripts/om-publish.sh",
            file.path(Sys.getenv("HOME"), "Github/oceanmetrics/platform/scripts/om-publish.sh"))
  cand <- cand[file.exists(cand)]
  if (!length(cand)) stop("om-publish.sh not found (set OM_PUBLISH to oceanmetrics/platform scripts/om-publish.sh)")
  normalizePath(cand[1])
}

#' Arguments of om-publish.sh for one file or folder
#'
#' A dry run unless `really = TRUE`. The prefix must be a folder the storage Worker serves (`atlas/...`,
#' `indicators/...`, `gazetteer/...`): the bucket root is neither published by om-publish.sh nor served by the Worker,
#' so an empty prefix or `/` is refused here.
#'
#' @param local file or folder to publish
#' @param prefix destination prefix in the bucket, e.g. `atlas/aquamaps_eov`
#' @param really `TRUE` uploads; `FALSE` (default) lists what would go
#' @return character vector of arguments for `system2(om_publish_path(), ...)`
om_publish_args <- function(local, prefix, really = FALSE) {
  stopifnot(
    length(local) == 1, length(prefix) == 1,
    "a prefix is required: the bucket root is not published" = nzchar(gsub("/", "", prefix)),
    "the prefix is a key, not a url" = !grepl("://", prefix, fixed = T))
  c(if (really) "--really" else "--dry-run", shQuote(local), sub("^/+", "", sub("/+$", "", prefix)))
}
