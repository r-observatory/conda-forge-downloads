`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L || (length(a) == 1L && is.na(a))) b else a

# conda metapackages, never CRAN or Bioconductor packages even when the
# stripped name is in a ledger (CRAN's archived `essentials` is not r-essentials).
CONDA_METAPACKAGES <- c("r-base", "r-essentials", "r-recommended")

# Rows the summary may hold: a cran or bioc origin, and not a metapackage.
summary_in_scope <- function(package, origin)
  origin %in% c("cran", "bioc") & !(package %in% CONDA_METAPACKAGES)

#' Classify conda package names against the shared identity maps. Strips the
#' channel prefix (bioconductor- else r-) and resolves each name via
#' robservatory::resolve_identity. Out-of-scope names and CONDA_METAPACKAGES
#' get origin='other'.
resolve_identities <- function(packages, maps) {
  n <- length(packages)
  origin    <- rep("other", n)
  canonical <- rep(NA_character_, n)
  state     <- rep(NA_character_, n)
  for (i in seq_len(n)) {
    p <- packages[i]
    if (p %in% CONDA_METAPACKAGES) next  # checked before the ledger lookup
    if (startsWith(p, "bioconductor-")) {
      stripped <- substring(p, nchar("bioconductor-") + 1L); hint <- "bioc"
    } else if (startsWith(p, "r-")) {
      stripped <- substring(p, nchar("r-") + 1L); hint <- "cran"
    } else {
      next  # no R channel prefix: leave as other
    }
    r <- robservatory::resolve_identity(stripped, maps, prefix_hint = hint)
    if (isTRUE(r$in_scope)) {
      origin[i]    <- r$origin
      canonical[i] <- r$canonical_name
      state[i]     <- r$identity_state
    }
  }
  data.frame(package = packages, origin = origin,
             canonical_name = canonical, identity_state = state,
             stringsAsFactors = FALSE)
}

# Shared DDL for the daily-series table: (package, date, count) plus a date index.
daily_table_ddl <- function(table) sprintf(
  "CREATE TABLE IF NOT EXISTS %s (
     package TEXT NOT NULL, date TEXT NOT NULL, count INTEGER NOT NULL,
     PRIMARY KEY (package, date));
   CREATE INDEX IF NOT EXISTS idx_%s_date ON %s(date);",
  table, table, table)

# Write the daily-series table for one shard. daily_df has (package, date, count).
export_shard <- function(path, daily_df) {
  unlink(path)
  con <- DBI::dbConnect(RSQLite::SQLite(), path); on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")
  for (stmt in strsplit(daily_table_ddl(DAILY_TABLE), ";\\s*")[[1]]) if (nzchar(trimws(stmt))) DBI::dbExecute(con, stmt)
  DBI::dbWriteTable(con, DAILY_TABLE, daily_df, append = TRUE)
  DBI::dbExecute(con, "VACUUM")
}

# Trailing-window rows of the daily series, for the recent shard.
extract_recent <- function(con, cutoff_date, table)
  DBI::dbGetQuery(con, sprintf("SELECT package, date, count FROM %s WHERE date >= ? ORDER BY package, date", table),
                  params = list(cutoff_date))

# All daily rows for a calendar year, for the per-year archive shards.
extract_year <- function(con, year, table)
  DBI::dbGetQuery(con, sprintf("SELECT package, date, count FROM %s WHERE substr(date,1,4)=? ORDER BY package, date", table),
                  params = list(as.character(year)))

# Descending rank (1 = largest x), ties get the minimum rank.
rank_desc <- function(x) as.integer(rank(-x, ties.method = "min"))

# Zero-row data.frame with exactly the SUMMARY_COLS columns, correctly typed.
empty_summary <- function() {
  df <- as.data.frame(setNames(rep(list(character(0)), length(SUMMARY_COLS)), SUMMARY_COLS),
                      stringsAsFactors = FALSE)
  for (c in c("total_30d","total_90d","total_365d","rank_30d","rank_90d","rank_365d")) df[[c]] <- integer(0)
  for (c in c("avg_daily_30d","trend")) df[[c]] <- numeric(0)
  df$identity_state <- character(0)
  df
}

# Per-package 30/90/365-day rolling summary, ranked and joined to identity_df.
# `daily_con`'s table may hold only a partial working set (e.g. an incremental
# run's rolling recent window plus touched-year shards, not full history). If
# `prior_summary` (the previously published summary) is supplied, it is merged
# in via merge_prior_summary() so first_date/last_date and the full roster
# survive even when the working DB itself is partial; when it is NULL (the
# cold-bootstrap path, where the working DB already holds full history) the
# result is exactly what was computed, unchanged from before.
build_summary <- function(daily_con, identity_df, daily_table, anchor_date = NULL, prior_summary = NULL) {
  if (is.null(anchor_date)) {
    anchor_date <- DBI::dbGetQuery(daily_con, sprintf("SELECT MAX(date) AS d FROM %s", daily_table))$d
  }
  m <- if (length(anchor_date) == 0L || is.na(anchor_date)) {
    empty_summary()
  } else {
    a <- as.Date(anchor_date)
    start <- function(days) as.character(a - (days - 1L))
    prev_lo <- as.character(a - 59L); prev_hi <- start(30L)  # prior-30d window [a-59, a-30)
    sql <- sprintf(
      "SELECT package,
         SUM(CASE WHEN date >= '%s' THEN count ELSE 0 END) AS total_30d,
         SUM(CASE WHEN date >= '%s' THEN count ELSE 0 END) AS total_90d,
         SUM(CASE WHEN date >= '%s' THEN count ELSE 0 END) AS total_365d,
         SUM(CASE WHEN date >= '%s' AND date < '%s' THEN count ELSE 0 END) AS prev_30d,
         MIN(date) AS first_date, MAX(date) AS last_date
       FROM %s WHERE date <= '%s' GROUP BY package",
      start(30L), start(90L), start(365L), prev_lo, prev_hi, daily_table, anchor_date)
    agg <- DBI::dbGetQuery(daily_con, sql)
    if (nrow(agg) == 0L) {
      empty_summary()
    } else {
      mm <- merge(agg, identity_df, by = "package", all.x = TRUE)
      mm$origin <- ifelse(is.na(mm$origin), "other", mm$origin)
      mm$identity_state <- if ("identity_state" %in% names(mm)) mm$identity_state else NA_character_
      mm <- mm[summary_in_scope(mm$package, mm$origin), , drop = FALSE]  # promote only in-scope
      if (nrow(mm) == 0L) {
        empty_summary()
      } else {
        mm$package_lower <- tolower(mm$package)
        mm$avg_daily_30d <- round(mm$total_30d / 30, 2)
        mm$trend <- ifelse(mm$prev_30d > 0, round((mm$total_30d - mm$prev_30d) / mm$prev_30d * 100, 2), NA_real_)
        mm$rank_30d  <- rank_desc(mm$total_30d)
        mm$rank_90d  <- rank_desc(mm$total_90d)
        mm$rank_365d <- rank_desc(mm$total_365d)
        mm <- mm[order(mm$rank_30d), ]
        mm[, SUMMARY_COLS]
      }
    }
  }

  if (is.null(prior_summary)) return(m)
  merge_prior_summary(m, prior_summary)
}

# Merge a freshly built (possibly partial) summary `m` with the prior
# published summary, so an incremental run whose working DB only covers a
# rolling window does not regress first_date/last_date or drop packages whose
# only activity falls outside that window.
#   - Packages in both `m` and `prior_summary`: keep m's recomputed
#     totals/ranks/avg/trend/origin/canonical_name/package_lower, but widen
#     first_date/last_date to also cover the prior summary's span.
#   - Packages only in `prior_summary` (inactive in the working DB): carried
#     forward as-is except totals are zeroed and trend is NA.
#   - rank_30d/rank_90d/rank_365d are recomputed over the full union.
merge_prior_summary <- function(m, prior_summary) {
  if (is.null(prior_summary) || nrow(prior_summary) == 0L) return(m)

  # Backfill any SUMMARY_COLS column missing from an older-schema prior summary
  # (e.g. identity_state added after that summary was published) before any
  # `[, SUMMARY_COLS]` select is attempted on either frame.
  for (col in SUMMARY_COLS) {
    if (!(col %in% names(prior_summary))) prior_summary[[col]] <- NA
    if (!(col %in% names(m)))             m[[col]]             <- NA
  }

  # Drop prior rows that are out of scope under the current in-scope filter
  # (origin == "other", or a metapackage) so they are never carried forward again.
  prior_summary <- prior_summary[summary_in_scope(prior_summary$package, prior_summary$origin), , drop = FALSE]
  if (nrow(prior_summary) == 0L) return(m)

  both       <- intersect(m$package, prior_summary$package)
  only_prior <- setdiff(prior_summary$package, m$package)

  if (length(both) > 0L) {
    pr  <- prior_summary[match(both, prior_summary$package), c("package", "first_date", "last_date")]
    idx <- match(pr$package, m$package)
    m$first_date[idx] <- as.character(pmin(as.Date(m$first_date[idx]), as.Date(pr$first_date)))
    m$last_date[idx]  <- as.character(pmax(as.Date(m$last_date[idx]),  as.Date(pr$last_date)))
  }

  if (length(only_prior) > 0L) {
    extra <- prior_summary[match(only_prior, prior_summary$package), , drop = FALSE]
    extra$total_30d  <- 0L; extra$total_90d <- 0L; extra$total_365d <- 0L
    extra$avg_daily_30d <- 0
    extra$trend <- NA_real_
    m <- rbind(m, extra[, SUMMARY_COLS])
  }

  m$rank_30d  <- rank_desc(m$total_30d)
  m$rank_90d  <- rank_desc(m$total_90d)
  m$rank_365d <- rank_desc(m$total_365d)
  m <- m[order(m$rank_30d), ]
  rownames(m) <- NULL
  m[, SUMMARY_COLS]
}

# Read the SUMMARY_TABLE embedded in a downloaded recent shard, for carrying
# the prior published summary forward into the next incremental build_summary
# call. Returns NULL if the file has no such table (e.g. an older shard).
read_summary_table <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  if (SUMMARY_TABLE %in% DBI::dbListTables(con))
    DBI::dbGetQuery(con, sprintf("SELECT * FROM %s", SUMMARY_TABLE))
  else
    NULL
}

# Shared DDL for the summary table: the Task 5 SUMMARY_COLS, used both in the
# standalone summary shard and embedded into the recent shard.
summary_table_ddl <- function(table) sprintf(
  "CREATE TABLE IF NOT EXISTS %s (
     package TEXT PRIMARY KEY, package_lower TEXT, origin TEXT, canonical_name TEXT,
     total_30d INTEGER, total_90d INTEGER, total_365d INTEGER,
     rank_30d INTEGER, rank_90d INTEGER, rank_365d INTEGER,
     avg_daily_30d REAL, trend REAL, first_date TEXT, last_date TEXT, identity_state TEXT);", table)

# Shared DDL for the name-identity cache: one row per package known so far, so a
# transient CRAN/Bioc name-map fetch failure can fall back to the prior mapping.
packages_table_ddl <- function(table) sprintf(
  "CREATE TABLE IF NOT EXISTS %s (
     package TEXT PRIMARY KEY, origin TEXT, canonical_name TEXT);", table)

# Write a minimal SQLite file containing only the summary table (for the merger).
export_summary_shard <- function(path, summary_df) {
  unlink(path)
  con <- DBI::dbConnect(RSQLite::SQLite(), path); on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")
  DBI::dbExecute(con, summary_table_ddl(SUMMARY_TABLE))
  DBI::dbWriteTable(con, SUMMARY_TABLE, summary_df, append = TRUE)
  DBI::dbExecute(con, "VACUUM")
}

# Embed the summary table and the name-identity cache into the recent shard
# (which already holds the daily table), so a single download answers most
# queries and the next run can fall back to the cache if the name maps fail.
embed_aux <- function(recent_path, summary_df, packages_df) {
  con <- DBI::dbConnect(RSQLite::SQLite(), recent_path); on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", SUMMARY_TABLE))
  DBI::dbExecute(con, summary_table_ddl(SUMMARY_TABLE))
  DBI::dbWriteTable(con, SUMMARY_TABLE, summary_df, append = TRUE)
  DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", PACKAGES_TABLE))
  DBI::dbExecute(con, packages_table_ddl(PACKAGES_TABLE))
  DBI::dbWriteTable(con, PACKAGES_TABLE, packages_df[c("package", "origin", "canonical_name")], append = TRUE)
}

# Row count and date span of a shard's daily rows, for the manifest's per-shard
# coverage table. NA span when the shard is empty (e.g. a not-yet-seen year).
coverage <- function(rows) {
  if (nrow(rows) == 0L) return(list(rows = 0L, date_min = NA, date_max = NA))
  list(rows = nrow(rows), date_min = min(rows$date), date_max = max(rows$date))
}

# Overlay this run's shard-coverage updates onto the prior manifest's `shards`
# map, leaving untouched shards (not re-exported this run) as they were.
merge_shard_coverage <- function(prev, updates) {
  out <- prev %||% list()
  for (k in names(updates)) out[[k]] <- updates[[k]]
  out
}

#' Compute the lowercase hex SHA-256 of a file's exact on-disk bytes.
#'
#' Uses whatever the runner already provides, in preference order:
#'   1. digest  package        (if installed)
#'   2. openssl package        (if installed)
#'   3. sha256sum (coreutils)  - present on the ubuntu-latest CI runner
#'   4. shasum -a 256 (BSD)    - macOS/local fallback
#' No heavy dependency is declared: on CI (which installs only RSQLite,
#' jsonlite, testthat, DBI) the coreutils `sha256sum` path is used. If a
#' sibling pipeline already declares `digest`, that path wins automatically.
file_sha256 <- function(path) {
  if (requireNamespace("digest", quietly = TRUE)) {
    return(tolower(digest::digest(file = path, algo = "sha256")))
  }
  if (requireNamespace("openssl", quietly = TRUE)) {
    con <- file(path, open = "rb")
    on.exit(close(con), add = TRUE)
    return(tolower(as.character(openssl::sha256(con))))
  }
  sha_tool <- Sys.which("sha256sum")
  if (nzchar(sha_tool)) {
    out <- system2(sha_tool, shQuote(path), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  shasum_tool <- Sys.which("shasum")
  if (nzchar(shasum_tool)) {
    out <- system2(shasum_tool, c("-a", "256", shQuote(path)), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  stop("No SHA-256 backend found (need one of: digest, openssl, sha256sum, shasum)")
}

#' Build the integrity / completeness core describing a finalized SQLite file.
#'
#' Returns a named list of TOP-LEVEL manifest fields computed from the exact
#' on-disk bytes of `db_path` (call this only after the file is finalized):
#'   * db_filename - basename of the file
#'   * db_bytes    - byte size of the file as a double. Deliberately NOT cast
#'                   to integer: R's integer range is 32-bit and overflows to
#'                   NA (serialized as the string "NA") for files >= ~2 GiB.
#'   * db_sha256   - lowercase hex sha256 of the file's exact bytes
#'   * tables      - named list mapping each user table to its row count
#'   * complete    - passed through by the caller. complete = the DB holds the
#'                   full, non-partial dataset (a full rebuild each run);
#'                   freshness is tracked separately via generated_at (and
#'                   last_changed). A pipeline with a genuine partial/bootstrap
#'                   state would derive this instead of hardcoding it.
#' Lets a downstream merge content-verify the asset it pulls and confirm the
#' expected tables/rows are present.
summary_integrity_core <- function(db_path, complete = TRUE) {
  stopifnot(file.exists(db_path))

  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  tables <- tryCatch({
    tbl_names <- DBI::dbGetQuery(con, "
      SELECT name FROM sqlite_master
       WHERE type = 'table' AND name NOT LIKE 'sqlite_%'
       ORDER BY name")$name

    stats::setNames(
      lapply(tbl_names, function(t) {
        DBI::dbGetQuery(con, sprintf('SELECT count(*) AS n FROM "%s"', t))$n
      }),
      tbl_names
    )
  }, finally = DBI::dbDisconnect(con))

  # db_bytes/db_sha256 read the raw on-disk file only after the connection
  # above is closed, so no open handle or journal file skews the hash/size.
  list(
    db_filename = basename(db_path),
    db_bytes    = file.size(db_path),
    db_sha256   = file_sha256(db_path),
    tables      = tables,
    complete    = complete
  )
}

# Write data_dictionary, the descriptions kept in `csv`, into each database file
# of `paths`. Returns whether that changed a file. A fault is a warning: it must
# not cost the day.
describe_files <- function(paths, csv) {
  changed <- FALSE
  tryCatch({
    rows <- read_dictionary(csv)
    for (path in paths) {
      con <- DBI::dbConnect(RSQLite::SQLite(), path)
      changed <- tryCatch(write_dictionary(con, rows), finally = DBI::dbDisconnect(con)) || changed
    }
  }, error = function(e) {
    cat("::warning::data_dictionary not written: ", conditionMessage(e), "\n", sep = "")
  })
  invisible(changed)
}

# Write the manifest as pretty JSON. `changed_shards` must be passed as a list
# (e.g. as.list(character(0)) or as.list(chr_vec)) so it serializes as a JSON
# array even when empty, never as `{}` or `null`. `core` (optional) is a named
# list of TOP-LEVEL fields (from summary_integrity_core()) merged into the
# manifest via `obj <- c(obj, core)` so they serialize as top-level keys, not
# nested - used to attach the integrity/completeness core describing the
# summary DB the downstream merge pulls.
write_manifest <- function(path, obj, core = NULL) {
  if (!is.null(core)) obj <- c(obj, core)
  writeLines(jsonlite::toJSON(obj, auto_unbox = TRUE, pretty = TRUE, null = "null"), path)
}

# Render the GitHub release body (markdown) from a manifest object. `caveat` is
# the one project-specific line (channel/counting caveats differ between
# conda-forge-downloads and bioconda-downloads even though this file is shared
# verbatim); everything else is driven off the SHARD_PREFIX / PUBLISH_REPO
# constants from config.R so the two repos render structurally identical notes.
write_release_notes <- function(path, manifest, caveat) {
  ts  <- function(s) if (is.null(s) || is.na(s)) "n/a" else sub("Z$", " UTC", sub("T", " ", s))
  big <- function(x) if (is.null(x) || length(x) == 0 || is.na(x)) "0" else
    formatC(as.numeric(x), format = "d", big.mark = ",")
  cs <- manifest$changed_shards
  changed <- if (length(cs) == 0) {
    if (identical(manifest$source_kind, "frozen")) "none (source unreachable this run)"
    else "none (no new data this run)"
  } else paste(unlist(cs), collapse = ", ")

  lines <- c(
    sprintf("Daily per-package download statistics published to [%s](https://github.com/%s).",
            PUBLISH_REPO, PUBLISH_REPO),
    "",
    sprintf(paste0("This is a single rolling release. Assets are SQLite shards: per-year archives ",
                   "(`%1$s-YYYY.db`), a rolling window (`%1$s-recent.db`), and a summary-only file ",
                   "(`%1$s-summary.db`), alongside `manifest.json`. Each run replaces only the shards ",
                   "that changed."), SHARD_PREFIX),
    "",
    "| | |",
    "|---|---|",
    sprintf("| **Last checked** | %s |", ts(manifest$last_checked)),
    sprintf("| **Source this run** | %s |", manifest$source_kind %||% "n/a"),
    sprintf("| **Latest day** | %s |", manifest$summary$latest_date %||% "n/a"),
    sprintf("| **Packages tracked** | %s |", big(manifest$summary$packages)),
    sprintf("| **Changed this run** | %s |", changed),
    "",
    sprintf("> %s", caveat),
    "",
    "## Shard coverage",
    "",
    "| Shard | Rows | From | To |",
    "|---|---:|---|---|")
  shards <- manifest$shards %||% list()
  for (nm in sort(names(shards))) {
    s <- shards[[nm]]
    lines <- c(lines, sprintf("| `%s` | %s | %s | %s |",
      nm, big(s$rows), s$date_min %||% "n/a", s$date_max %||% "n/a"))
  }
  lines <- c(lines, "",
    "_Fetch the rolling window:_",
    "```bash",
    sprintf("gh release download current --repo %s --pattern %s-recent.db", PUBLISH_REPO, SHARD_PREFIX),
    "```")
  writeLines(lines, path)
  invisible(NULL)
}
