# guard: no executed code of this repo names the retired AWS S3 bucket or its host, or calls an S3 client.
# the public files are read on https://storage.oceanmetrics.io (R/om_storage.R) and written by om-publish.sh; the S3
# bucket is read-only and will be deleted, so a reader that still names it breaks silently on that day ----

library(testthat)

# locate the repo root (works from the repo root or tests/testthat) ----
.root <- c(".", "../..")
.root <- normalizePath(.root[file.exists(file.path(.root, "_quarto.yml"))][1])

# what counts as naming S3: the bucket, its hosts (path-style, with or without the region; the virtual-hosted forms
# carry the bucket name), an s3:// uri, the aws cli's s3 command (lower case, as typed) and the aws.s3 package. another
# owner's bucket in another region (e.g. s3.us-west-2.amazonaws.com/pmtiles.navigator.protectedseas) is not ours
S3_PATTERN <- "(?i:s3\\.(us-east-1\\.)?amazonaws\\.com|oceanmetrics\\.io-public|s3://)|\\baws\\s+s3\\b|aws\\.s3"

# not executed: tests (inputs of the rebase tests), docs (*.md), rendered output (_output/, diagrams/*.svg: re-rendered
# from the sources checked here), dev/ notes, old/ folders, data
S3_SKIP <- "^(tests|_output|dev|data|node_modules)/|(^|/)old/|\\.(md|svg|bib|Rproj)$|^LICENSE$"

# the allow-list: file, a pattern the whole line must match, the number of such lines, and why it stays
S3_ALLOW <- list(
  list(
    file   = "R/om_storage.R",
    line   = "^\"(https://[a-z0-9.-]*amazonaws\\.com(/oceanmetrics\\.io-public)?|s3://oceanmetrics\\.io-public)\",?\\)?\\s+# ",
    n      = 5L,
    reason = "OM_STORAGE_LEGACY: the FROM side of om_storage_rebase(), which moves urls written inside published data (old registry rows) to the storage host at read time; never fetched"))

# the files of the repo that are code: tracked or new, not ignored ----
code_files <- function(root = .root) {
  f <- tryCatch(
    suppressWarnings(system2("git", c("-C", shQuote(root), "ls-files", "--cached", "--others", "--exclude-standard"),
                             stdout = TRUE, stderr = FALSE)),
    error = \(e) character())
  if (!length(f)) f <- list.files(root, recursive = TRUE, all.files = TRUE)
  f <- f[file.exists(file.path(root, f)) & !grepl(S3_SKIP, f)]
  sort(f[grepl("\\.(R|r|qmd|Rmd|yml|yaml|json|sh|ts|js|mjs|py|sql|html|css|mmd)$", f)])
}

# the lines of a notebook that are code: the YAML front matter and every fenced block (run or only shown: a reader
# copies the shown ones). prose is documentation and may tell the history ----
qmd_code_lines <- function(lines) {
  keep  <- logical(length(lines))
  fence <- NULL                                             # the open fence (its backticks or tildes)
  yaml  <- length(lines) > 0 && grepl("^---\\s*$", lines[1])
  for (i in seq_along(lines)) {
    l <- lines[i]
    if (yaml) {
      keep[i] <- TRUE
      if (i > 1 && grepl("^(---|\\.\\.\\.)\\s*$", l)) yaml <- FALSE
    } else if (is.null(fence)) {
      m <- regmatches(l, regexpr("^\\s*(`{3,}|~{3,})", l))
      if (length(m)) { fence <- trimws(m); keep[i] <- TRUE }
    } else {
      keep[i] <- TRUE
      if (grepl(paste0("^\\s*", substr(fence, 1, 1), "{", nchar(fence), ",}\\s*$"), l)) fence <- NULL
    }
  }
  keep
}

# every line of code that names S3: data.frame file, line, text ----
s3_hits <- function(files, root = .root) {
  out <- lapply(files, \(f) {
    l    <- readLines(file.path(root, f), warn = FALSE, encoding = "UTF-8")
    code <- if (grepl("\\.(qmd|Rmd)$", f)) qmd_code_lines(l) else rep(TRUE, length(l))
    i    <- which(code & grepl(S3_PATTERN, l, perl = TRUE, useBytes = TRUE))
    data.frame(file = rep(f, length(i)), line = i, text = trimws(l[i]), stringsAsFactors = FALSE)
  })
  do.call(rbind, c(out, list(data.frame(file = character(), line = integer(), text = character()))))
}

is_allowed <- function(hits) {
  vapply(seq_len(nrow(hits)), \(k) any(vapply(S3_ALLOW, \(a)
    hits$file[k] == a$file && grepl(a$line, hits$text[k], perl = TRUE), NA)), NA)
}

test_that("the scanner: code is checked, prose is not, and the S3 forms are all seen", {
  d <- tempfile("s3-scan-"); dir.create(file.path(d, "R"), recursive = TRUE)
  writeLines(c(
    "---", "om:", "  output: https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public/a.json", "---",   # 3
    "", "Until 2026 this read s3://oceanmetrics.io-public/a.parquet with `aws s3 cp` (prose: history).",
    "", "```{r}", "#| eval: false", "u <- 'https://oceanmetrics.io-public.s3.amazonaws.com/a.parquet'", "```",   # 10
    "", "```sql", "SELECT * FROM 's3://oceanmetrics.io-public/a.parquet';", "```",                                # 14
    "", "```{bash}", "aws s3 sync out s3://some-bucket/x", "```",                                                 # 18
    "", "Text again: https://s3.amazonaws.com/oceanmetrics.io-public/x."),
    file.path(d, "a.qmd"))
  writeLines(c("librarian::shelf(aws.s3)", "u <- 'HTTPS://S3.amazonaws.com/OceanMetrics.io-public/x'",
               "ok <- 'https://s3.us-west-2.amazonaws.com/pmtiles.navigator.protectedseas/eez.pmtiles'",
               "ok <- 'https://storage.oceanmetrics.io/atlas/x'   # the AWS S3 bucket is retired"), file.path(d, "R/b.R"))
  h <- s3_hits(c("a.qmd", "R/b.R"), d)
  expect_equal(h$line[h$file == "a.qmd"], c(3L, 10L, 14L, 18L))
  expect_equal(h$line[h$file == "R/b.R"], c(1L, 2L))
  expect_false(any(is_allowed(h)))
})

test_that("the files checked include the rules, every notebook and the site configuration, and no test or output", {
  f <- code_files()
  expect_true(all(c("R/om_storage.R", "R/eov_share.R", "aquamaps_eov.qmd", "explore_geoarrow.qmd",
                    "ingest_indicators.qmd", "index.qmd", "_quarto.yml", "diagrams/eov_pipeline.mmd") %in% f))
  expect_false(any(grepl("^(tests|_output|dev)/", f)))
})

test_that("no executed code names the S3 bucket, its host or an S3 client (allow-list: R/om_storage.R legacy forms)", {
  h   <- s3_hits(code_files())
  bad <- h[!is_allowed(h), ]
  expect_equal(
    sprintf("%s:%d: %s", bad$file, bad$line, bad$text), character(),
    info = "read the bucket on OM_STORAGE_HOST (R/om_storage.R: om_storage_url, om_storage_rebase) and publish with om-publish.sh")
})

test_that("the allow-list is exact: each entry matches the number of lines it names, each with a reason", {
  h <- s3_hits(code_files())
  for (a in S3_ALLOW) {
    expect_true(nzchar(a$reason))
    expect_equal(sum(h$file == a$file & grepl(a$line, h$text, perl = TRUE)), a$n, info = a$file)
  }
})

test_that("every storage url written in code is on the one storage host", {
  # a host like storage.oceanmetrics.io must come from OM_STORAGE_HOST or be that same literal (YAML front matter and
  # the copy-and-run examples cannot call R): no other spelling, no plain http
  f <- code_files()
  l <- unlist(lapply(f, \(x) readLines(file.path(.root, x), warn = FALSE)))
  u <- unlist(regmatches(l, gregexpr("[a-z0-9+.-]*:?/?/?storage\\.oceanmetrics\\.io", l, perl = TRUE)))
  source(file.path(.root, "R/om_storage.R"), local = TRUE)
  expect_true(all(u %in% c(OM_STORAGE_HOST, "storage.oceanmetrics.io")), info = paste(setdiff(u, OM_STORAGE_HOST), collapse = " "))
})
