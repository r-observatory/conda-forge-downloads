# dictionary.csv against the files run_update() writes. Like helpers.R, the same
# in both conda channels.
.dictionary_csv <- file.path(.root, "dictionary.csv")

.shard <- function(what) paste0(SHARD_PREFIX, "-", what, ".db")

# A run on the day after the newest counts. `store` is the folder that holds the
# published release, or NULL when there is none yet.
.run <- function(out, store = NULL, dictionary, now = "2026-07-01 05:00:00") {
  daily <- data.frame(date = c("2025-12-31", "2026-06-29", "2026-06-30"), package = "r-mass",
                      count = c(1L, 10L, 5L), stringsAsFactors = FALSE)
  files <- if (is.null(store)) character() else list.files(store, "\\.(db|json)$")
  io <- fake_io(release_present = !is.null(store), daily = daily, cran = "MASS", now = now,
                shards = stats::setNames(as.list(file.path(store, files)), files))
  run_update(io, out, live_floor = 1L, bioc_floor = 0L, dictionary = dictionary)
}

# A small dictionary.csv of its own, so that a fault in the real one cannot
# fail these tests.
.small_dictionary <- function(text, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c('"table_name","column_name","description","unit","null_means","source"',
               sprintf('"%s","","%s","","",""', SUMMARY_TABLE, text)), path)
  path
}

# The tables are spread over several files, so each file is compared with the
# rows about its own tables.
.undescribed <- function(files, rows) {
  found <- character()
  problems <- character()
  for (file in files) {
    con <- DBI::dbConnect(RSQLite::SQLite(), file)
    tables <- DBI::dbListTables(con)
    problems <- c(problems, dictionary_problems(con, rows[rows$table_name %in% tables, ]))
    DBI::dbDisconnect(con)
    found <- c(found, tables)
  }
  c(unique(problems), sprintf("%s is described but in no file", setdiff(rows$table_name, found)))
}

.dictionary_of <- function(file) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file)
  on.exit(DBI::dbDisconnect(con))
  if (DBI::dbExistsTable(con, "data_dictionary")) DBI::dbReadTable(con, "data_dictionary")
}

.manifest <- function(dir) jsonlite::read_json(file.path(dir, "manifest.json"))

test_that("the run publishes a description of every table and column", {
  # The daily job sets this: a missing description must not cost the day.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  out <- withr::local_tempdir()
  files <- file.path(out, .run(out, dictionary = .dictionary_csv)$changed_shards)
  expect_setequal(basename(files), .shard(c("2025", "2026", "recent", "summary")))
  rows <- read_dictionary(.dictionary_csv)
  expect_equal(.undescribed(files, rows), character(0))
  for (file in files) expect_equal(.dictionary_of(file), rows, info = basename(file))
  expect_equal(.manifest(out)$tables$data_dictionary, nrow(rows))
  expect_equal(.manifest(out)$db_sha256, file_sha256(file.path(out, .shard("summary"))))
})

test_that("a dictionary that cannot be read is a warning, and the day is published without it", {
  bad <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  out <- withr::local_tempdir()
  expect_output(res <- .run(out, dictionary = bad),
                "::warning::data_dictionary not written: .*no column")
  expect_length(res$changed_shards, 4L)
  for (file in res$changed_shards) expect_null(.dictionary_of(file.path(out, file)), info = file)
  expect_named(.manifest(out)$tables, SUMMARY_TABLE)
})

test_that("without new counts, the summary goes up again only when a description changed", {
  store <- withr::local_tempdir()
  first <- .small_dictionary("One row per package.")
  .run(store, dictionary = first)
  before <- .manifest(store)

  out <- withr::local_tempdir()
  expect_length(.run(out, store, first, now = "2026-07-02 05:00:00")$changed_shards, 0L)
  expect_equal(.manifest(out)$db_sha256, before$db_sha256)
  expect_equal(.manifest(out)$last_changed, before$last_changed)

  bad <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  out <- withr::local_tempdir()
  expect_output(res <- .run(out, store, bad, now = "2026-07-02 05:00:00"), "::warning::data_dictionary")
  expect_length(res$changed_shards, 0L)
  expect_equal(.manifest(out)$db_sha256, before$db_sha256)

  out <- withr::local_tempdir()
  res <- .run(out, store, .small_dictionary("Another text."), now = "2026-07-02 05:00:00")
  expect_equal(res$changed_shards, .shard("summary"))
  summary <- file.path(out, .shard("summary"))
  expect_equal(.dictionary_of(summary)$description, "Another text.")
  expect_equal(read_summary_table(summary), read_summary_table(file.path(store, .shard("summary"))))
  after <- .manifest(out)
  expect_equal(after$changed_shards, list(.shard("summary")))
  expect_equal(after$db_sha256, file_sha256(summary))
  expect_equal(after$db_bytes, file.size(summary))
  expect_equal(after$shards, before$shards)
  # It says when the counts changed, and they did not.
  expect_equal(after$last_changed, before$last_changed)
})
