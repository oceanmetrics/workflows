# tests for R/om_storage.R: the storage host, the url builder, the read-time rebase of old S3 urls and the
# arguments of the one publisher. the S3 names below are test inputs: nothing here fetches from them ----

library(testthat)

# locate and source the rules (works from the repo root or tests/testthat) ----
.src <- c("R/om_storage.R", "../../R/om_storage.R")
.src <- .src[file.exists(.src)][1]
source(.src)

S3_PATH    <- "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public"
S3_VIRTUAL <- "https://oceanmetrics.io-public.s3.amazonaws.com"

# host and urls ----
test_that("host: the one storage host is storage.oceanmetrics.io, and no legacy form is the host", {
  expect_equal(OM_STORAGE_HOST, "https://storage.oceanmetrics.io")
  expect_false(OM_STORAGE_HOST %in% OM_STORAGE_LEGACY)
  expect_true(all(grepl("amazonaws\\.com|^s3://", OM_STORAGE_LEGACY)))
})

test_that("url: a key or a prefix on the storage host, leading slashes dropped, a trailing slash kept", {
  expect_equal(om_storage_url("indicators/indicators.json"), "https://storage.oceanmetrics.io/indicators/indicators.json")
  expect_equal(om_storage_url("gazetteer/"), "https://storage.oceanmetrics.io/gazetteer/")
  expect_equal(om_storage_url("/obis-h3/collection.json", "https://storage.oceanmetrics.io/"),
               "https://storage.oceanmetrics.io/obis-h3/collection.json")
  expect_equal(om_storage_url(c("atlas/a.json", "atlas/b.json")),
               c("https://storage.oceanmetrics.io/atlas/a.json", "https://storage.oceanmetrics.io/atlas/b.json"))
  expect_error(om_storage_url("atlas/a.json", "ftp://x"))
  expect_error(om_storage_url("atlas/a.json", "http://storage.oceanmetrics.io"))
})

# rebase ----
test_that("rebase: every form of the retired bucket moves to the storage host with the same key", {
  key <- "marine-atlas/cog/global05/a.tif"
  for (h in OM_STORAGE_LEGACY)
    expect_equal(om_storage_rebase(paste0(h, "/", key)), paste0("https://storage.oceanmetrics.io/", key), info = h)
  expect_equal(om_storage_rebase(paste0(S3_PATH, "/atlas/x.tif?b=2#x")), "https://storage.oceanmetrics.io/atlas/x.tif?b=2#x")
  expect_equal(om_storage_rebase(paste0("{\"href\": \"", S3_PATH, "\"}")), "{\"href\": \"https://storage.oceanmetrics.io\"}")
  expect_equal(om_storage_rebase(paste0("/vsicurl/", S3_PATH, "/atlas/x.tif")), "/vsicurl/https://storage.oceanmetrics.io/atlas/x.tif")
  expect_equal(om_storage_rebase(paste0(S3_VIRTUAL, "/gazetteer/a.json ", S3_PATH, "/gazetteer/b.json")),
               "https://storage.oceanmetrics.io/gazetteer/a.json https://storage.oceanmetrics.io/gazetteer/b.json")
})

test_that("rebase: other buckets, other hosts, relative hrefs, NA and rebased urls are left alone", {
  same <- c(
    "https://storage.oceanmetrics.io/indicators/coverage.parquet",                       # already rebased
    "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public-logs/x.json",             # a bucket whose name begins with ours
    "https://oceanmetrics.io-public.s3.amazonaws.com.example.org/x.json",                # a host that begins with ours
    "https://s3.us-west-2.amazonaws.com/pmtiles.navigator.protectedseas/eez.pmtiles",    # someone else's bucket
    "https://erddap.oceanmetrics.io/erddap/griddap/jplMURSST41.csv?analysed_sst%5B(last)%5D",
    "../score_risk.tif", "")
  expect_equal(om_storage_rebase(same), same)
  expect_equal(om_storage_rebase(c(NA, paste0(S3_PATH, "/a"))), c(NA, "https://storage.oceanmetrics.io/a"))
  expect_equal(om_storage_rebase(NA_character_), NA_character_)
  expect_equal(om_storage_rebase(character()), character())
  once <- om_storage_rebase(paste0(S3_PATH, "/atlas/a.json"))
  expect_equal(om_storage_rebase(once), once)                                          # idempotent
})

test_that("rebase: a registry Parquet with old and new rows reads as storage urls only (the aquamaps_native case)", {
  skip_if_not_installed("duckdb")
  # regression: atlas/aquamaps_native/registry.parquet was published with 18,697 cog_url rows on the S3 host; the
  # notebook's verify chunk reads cog_url_005 and opens the COG, so an old row must resolve on the storage host
  f   <- tempfile(fileext = ".parquet")
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = T))
  DBI::dbExecute(con, paste0("
    COPY (SELECT * FROM (VALUES
      ('am_1', '", S3_PATH,    "/marine-atlas/cog/global05/aa11.tif'),
      ('am_2', '", S3_VIRTUAL, "/marine-atlas/cog/global05/bb22.tif'),
      ('am_3', 'https://storage.oceanmetrics.io/marine-atlas/cog/global05/cc33.tif'),
      ('am_4', NULL)) t(mdl_key, cog_url_005))
    TO '", f, "' (FORMAT parquet)"))
  reg <- DBI::dbGetQuery(con, paste0("SELECT * FROM read_parquet('", f, "') ORDER BY mdl_key"))
  reg$cog_url_005 <- om_storage_rebase(reg$cog_url_005)
  expect_equal(reg$cog_url_005, c(
    "https://storage.oceanmetrics.io/marine-atlas/cog/global05/aa11.tif",
    "https://storage.oceanmetrics.io/marine-atlas/cog/global05/bb22.tif",
    "https://storage.oceanmetrics.io/marine-atlas/cog/global05/cc33.tif",
    NA))
  expect_false(any(grepl("amazonaws", reg$cog_url_005)))
})

test_that("rebase: agrees with the platform's case table (the typescript and python twins)", {
  plat <- c("../platform", "../../../platform", file.path(Sys.getenv("HOME"), "Github/oceanmetrics/platform"))
  f    <- file.path(plat, "packages/catalog/fixtures/storage/cases.json")
  f    <- f[file.exists(f)][1]
  skip_if(is.na(f), "no platform checkout beside this repo")
  cases <- jsonlite::read_json(f)$rewrite
  # the cases this function covers: from the S3 forms (and storage itself) to the storage host
  from_ok <- c("S3_PATH_STYLE", "S3_VIRTUAL_HOST", "STORAGE_HOST", "s3", "s3-virtual", "storage")
  mine <- Filter(\(c) all(unlist(c$from) %in% from_ok) && c$to %in% c("STORAGE_HOST", "storage") &&
                   !all(unlist(c$from) %in% c("STORAGE_HOST", "storage")), cases)
  expect_gte(length(mine), 8)
  for (c in mine) expect_equal(om_storage_rebase(c$input), c$output, info = c$name)
})

# publish ----
test_that("publish: a dry run unless really, the local path quoted, the prefix a key", {
  expect_equal(om_publish_args("/tmp/a b/x.pmtiles", "indicators/tiles"), c("--dry-run", "'/tmp/a b/x.pmtiles'", "indicators/tiles"))
  expect_equal(om_publish_args("/tmp/x", "/atlas/aquamaps_eov/", really = TRUE), c("--really", "'/tmp/x'", "atlas/aquamaps_eov"))
  expect_false(any(grepl("delete", om_publish_args("/tmp/x", "atlas/x", really = TRUE))))
})

test_that("publish: the bucket root and a url are refused as a prefix", {
  # regression: the indicators PMTiles used to be put at the bucket root, which the storage Worker does not serve
  expect_error(om_publish_args("/tmp/x", ""), "prefix is required")
  expect_error(om_publish_args("/tmp/x", "/"), "prefix is required")
  expect_error(om_publish_args("/tmp/x", "https://storage.oceanmetrics.io/atlas"), "not a url")
})

test_that("publish: OM_PUBLISH names the script; a missing one stops", {
  f <- tempfile("om-publish-", fileext = ".sh"); writeLines("#!/bin/sh", f)
  withr::with_envvar(c(OM_PUBLISH = f), expect_equal(om_publish_path(), normalizePath(f)))
  withr::with_envvar(c(OM_PUBLISH = "", HOME = tempdir()), withr::with_dir(tempdir(), {
    skip_if(file.exists("../platform/scripts/om-publish.sh"))
    expect_error(om_publish_path(), "om-publish.sh not found")
  }))
})
