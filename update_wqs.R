# =============================================================================
# update_wqs.R
#
# Purpose: Check EPA's state water quality criteria spreadsheet for updates,
#          record what changed, and rebuild the state crosswalks the app uses.
#
# EPA regenerates the spreadsheet as it approves new or revised standards and
# links it from
#   https://www.epa.gov/wqs-tech/state-specific-water-quality-standards-effective-under-clean-water-act-cwa
#
# Usage (from the repository root):
#   Rscript update_wqs.R               download, compare, log, rebuild
#   Rscript update_wqs.R file.xlsx     use a spreadsheet you downloaded
# refresh_db.R runs this first, so a database refresh also picks up new
# criteria. Set SKIP_WQS_UPDATE=1 to skip it there.
#
# Steps
#   1. Download the spreadsheet. The link is read from the EPA page; WQS_URL
#      overrides it.
#   2. Stop if the file is identical to other/criteria-search-tool-data.xlsx.
#   3. Compare its criteria with other/national_wqs.csv by CRITERION_ID:
#        added    new criterion
#        removed  criterion no longer listed
#        revised  a removed and an added criterion with the same pollutant,
#                 use class and criterion type (EPA replaced the entry)
#        changed  same CRITERION_ID, different value, unit, date, ...
#   4. Replace other/criteria-search-tool-data.xlsx and other/national_wqs.csv.
#   5. Rebuild other/national_crosswalk/ and data/crosswalks/<ST>.csv for
#      every enabled jurisdiction whose crosswalk is generated (Python, see
#      other/build_national_crosswalk.py and other/build_state_crosswalks.py).
#      Puerto Rico's crosswalk (data/crosswalk_v2.csv) is maintained by hand;
#      changes to its criteria are logged and must be applied by hand.
#   6. Append the changes to data/wqs_changes.csv and one summary row to
#      data/wqs_updates.csv. The app reads both and tells users when a
#      jurisdiction's criteria changed.
#
# Review the changes (git diff data/crosswalks) and redeploy the app.
#
# Environment variables
#   WQS_URL       download from this address instead of the EPA page's link
#   PYTHON        Python with pandas, rapidfuzz, openpyxl (default "python")
#   WQS_REBUILD   set to 0 to log changes without rebuilding crosswalks
#   WQS_FORCE     set to 1 to compare even when the file is unchanged
#
# Packages: dplyr, readr, readxl, yaml, curl, digest
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

WQS_PAGE <- paste0(
  "https://www.epa.gov/wqs-tech/",
  "state-specific-water-quality-standards-effective-under-clean-water-act-cwa"
)
# Used when the link can't be read from the page.
WQS_FALLBACK_URL <- paste0(
  "https://www.epa.gov/system/files/documents/2025-07/",
  "criteria-search-tool-data.xlsx"
)
WQS_XLSX <- "other/criteria-search-tool-data.xlsx"
WQS_CSV <- "other/national_wqs.csv"
NATIONAL_XW <- "other/national_crosswalk/national_crosswalk.csv"
WQS_CHANGES_CSV <- "data/wqs_changes.csv"
WQS_UPDATES_CSV <- "data/wqs_updates.csv"

# Fields compared between versions. Citation fields (CRIT_SOURCE_ID,
# PDFPGNO) and LAST_ENTRY_IN_DB change without the criterion changing.
WQS_COMPARE <- c(
  POLLUTANT_NAME = "pollutant",
  CAS_NO = "CAS number",
  CRITERION_VALUE = "value",
  UNIT_NAME = "unit",
  CRITERIATYPEAQUAHUMHLTH = "aquatic life / human health",
  CRITERIATYPEFRESHSALTWATER = "fresh / salt water",
  CRITERIATYPE_ACUTECHRONIC = "acute / chronic",
  CRITERIATYPE_WATERORG = "water + organism / organism only",
  USE_CLASS_NAME_LOCATION_ETC = "use class",
  EFFECTIVE_DATE = "effective date"
)
# What makes two criteria "the same criterion" when EPA re-enters one under a
# new CRITERION_ID.
WQS_IDENTITY <- c(
  "ENTITY_ABBR", "POLLUTANT_NAME", "USE_CLASS_NAME_LOCATION_ETC",
  "CRITERIATYPEAQUAHUMHLTH", "CRITERIATYPEFRESHSALTWATER",
  "CRITERIATYPE_ACUTECHRONIC", "CRITERIATYPE_WATERORG"
)

wqs_log <- function(...) {
  cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "[WQS]", ..., "\n")
  flush.console()
}

# ── Download ──────────────────────────────────────────────────────────────────

wqs_handle <- function() {
  curl::new_handle(useragent = "Mozilla/5.0 (compatible; rp-tool criteria updater)")
}

find_wqs_url <- function() {
  env <- Sys.getenv("WQS_URL")
  if (nzchar(env)) {
    return(env)
  }
  html <- tryCatch(
    rawToChar(curl::curl_fetch_memory(WQS_PAGE, handle = wqs_handle())$content),
    error = function(e) ""
  )
  m <- regmatches(
    html,
    regexpr('href="[^"]*criteria-search-tool-data[^"]*\\.xlsx"', html)
  )
  if (!length(m)) {
    wqs_log("Download link not found on the EPA page; trying", WQS_FALLBACK_URL)
    return(WQS_FALLBACK_URL)
  }
  href <- sub('"$', "", sub('^href="', "", m))
  if (startsWith(href, "/")) href <- paste0("https://www.epa.gov", href)
  href
}

# ── Reading ───────────────────────────────────────────────────────────────────

# The workbook has a cover sheet (ReportName, ReportDateTime), a sources
# sheet and the criteria sheet. Sheets are found by their columns, not names.
read_wqs_xlsx <- function(path) {
  crit <- NULL
  report <- NA_character_
  for (s in readxl::excel_sheets(path)) {
    hdr <- names(readxl::read_excel(path, s, n_max = 0, .name_repair = "minimal"))
    if ("CRITERION_ID" %in% hdr) {
      crit <- readxl::read_excel(path, s, col_types = "text", trim_ws = FALSE)
    } else if ("ReportName" %in% hdr) {
      cover <- readxl::read_excel(path, s, col_names = FALSE, col_types = "text",
                                  .name_repair = "minimal")
      i <- which(cover[[1]] == "ReportDateTime")
      if (length(i)) report <- excel_datetime(cover[[2]][i[1]])
    }
  }
  if (is.null(crit)) stop("No sheet with a CRITERION_ID column in ", path, call. = FALSE)
  list(criteria = as.data.frame(crit), report_date = report)
}

# A date cell read as text is an Excel serial number.
excel_datetime <- function(x) {
  n <- suppressWarnings(as.numeric(x))
  if (is.na(n)) {
    return(x)
  }
  format(as.POSIXct(round(n * 86400), origin = "1899-12-30", tz = "UTC"), "%Y-%m-%d %H:%M:%S")
}

read_wqs_csv <- function(path = WQS_CSV) {
  as.data.frame(readr::read_csv(
    path,
    col_types = readr::cols(.default = "c"),
    na = "",
    progress = FALSE
  ))
}

# ── Comparing ─────────────────────────────────────────────────────────────────

# Blank and NA are the same; the CSV export lost its en dashes (U+FFFD).
wqs_norm <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- gsub("�", "–", x)
  trimws(gsub("\\s+", " ", x))
}

same_value <- function(a, b) {
  na <- suppressWarnings(as.numeric(a))
  nb <- suppressWarnings(as.numeric(b))
  num <- !is.na(na) & !is.na(nb)
  out <- a == b
  out[num] <- abs(na[num] - nb[num]) <= 1e-9 * pmax(abs(na[num]), abs(nb[num]))
  out
}

criterion_type_label <- function(aq, fs, ac, wo) {
  pick <- function(map, x) unname(map[x])
  parts <- cbind(
    pick(c(A = "aquatic life", H = "human health"), aq),
    pick(c(F = "freshwater", S = "saltwater"), fs),
    pick(c(A = "acute", C = "chronic"), ac),
    pick(c(W = "water + organism", O = "organism only"), wo)
  )
  apply(parts, 1, function(p) paste(p[!is.na(p)], collapse = ", "))
}

value_label <- function(v, u) {
  out <- trimws(paste(v, u))
  out[v == ""] <- ""
  out
}

# Returns one row per changed criterion.
compare_wqs <- function(old, new) {
  prep <- function(d) {
    for (f in unique(c("CRITERION_ID", WQS_IDENTITY, names(WQS_COMPARE)))) {
      d[[f]] <- wqs_norm(d[[f]])
    }
    d[!duplicated(d$CRITERION_ID), , drop = FALSE]
  }
  old <- prep(old)
  new <- prep(new)

  ident <- function(d) do.call(paste, c(lapply(WQS_IDENTITY, function(f) tolower(d[[f]])), sep = "\r"))
  gone <- old[!old$CRITERION_ID %in% new$CRITERION_ID, , drop = FALSE]
  came <- new[!new$CRITERION_ID %in% old$CRITERION_ID, , drop = FALSE]

  # Revised: exactly one removed and one added criterion share an identity.
  gk <- ident(gone)
  ck <- ident(came)
  one <- intersect(names(which(table(gk) == 1)), names(which(table(ck) == 1)))
  both_ids <- intersect(old$CRITERION_ID, new$CRITERION_ID)
  pairs <- rbind(
    data.frame(old_id = both_ids, new_id = both_ids,
               change = rep("changed", length(both_ids))),
    data.frame(old_id = gone$CRITERION_ID[match(one, gk)],
               new_id = came$CRITERION_ID[match(one, ck)], change = rep("revised", length(one))),
    data.frame(old_id = gone$CRITERION_ID[!gk %in% one],
               new_id = rep(NA_character_, sum(!gk %in% one)),
               change = rep("removed", sum(!gk %in% one))),
    data.frame(old_id = rep(NA_character_, sum(!ck %in% one)),
               new_id = came$CRITERION_ID[!ck %in% one],
               change = rep("added", sum(!ck %in% one)))
  )

  o <- old[match(pairs$old_id, old$CRITERION_ID), , drop = FALSE]
  n <- new[match(pairs$new_id, new$CRITERION_ID), , drop = FALSE]
  both <- pairs$change %in% c("changed", "revised")
  diff <- vapply(names(WQS_COMPARE), function(f) {
    d <- if (f == "CRITERION_VALUE") !same_value(o[[f]], n[[f]]) else o[[f]] != n[[f]]
    d & both
  }, logical(nrow(pairs)))
  diff <- matrix(diff, nrow = nrow(pairs), dimnames = list(NULL, names(WQS_COMPARE)))
  # Same content under a new ID, or unchanged: nothing to report.
  keep <- !both | rowSums(diff) > 0
  pairs <- pairs[keep, , drop = FALSE]
  o <- o[keep, , drop = FALSE]
  n <- n[keep, , drop = FALSE]
  diff <- diff[keep, , drop = FALSE]

  pick <- function(f) ifelse(is.na(n[[f]]), o[[f]], n[[f]])
  # Fields other than value and unit, described as "field: old -> new".
  other <- setdiff(names(WQS_COMPARE), c("CRITERION_VALUE", "UNIT_NAME"))
  details <- vapply(seq_len(nrow(pairs)), function(i) {
    f <- other[diff[i, other]]
    if (!length(f)) return("")
    paste(sprintf(
      "%s: %s -> %s", WQS_COMPARE[f],
      ifelse(o[i, f] == "", "(blank)", unlist(o[i, f])),
      ifelse(n[i, f] == "", "(blank)", unlist(n[i, f]))
    ), collapse = "; ")
  }, "")

  out <- data.frame(
    entity = pick("ENTITY_ABBR"),
    change = pairs$change,
    criterion_id = ifelse(is.na(pairs$new_id), pairs$old_id, pairs$new_id),
    old_criterion_id = ifelse(pairs$change == "revised", pairs$old_id, ""),
    pollutant = pick("POLLUTANT_NAME"),
    criterion_type = criterion_type_label(
      pick("CRITERIATYPEAQUAHUMHLTH"), pick("CRITERIATYPEFRESHSALTWATER"),
      pick("CRITERIATYPE_ACUTECHRONIC"), pick("CRITERIATYPE_WATERORG")
    ),
    use_class = pick("USE_CLASS_NAME_LOCATION_ETC"),
    old_value = ifelse(is.na(o$CRITERION_ID), "", value_label(o$CRITERION_VALUE, o$UNIT_NAME)),
    new_value = ifelse(is.na(n$CRITERION_ID), "", value_label(n$CRITERION_VALUE, n$UNIT_NAME)),
    details = details,
    effective_date = pick("EFFECTIVE_DATE"),
    stringsAsFactors = FALSE
  )
  out <- out[order(out$entity, tolower(out$pollutant), out$change), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# ── Crosswalks ────────────────────────────────────────────────────────────────

# Enabled jurisdictions and their crosswalk files. `generated` marks the ones
# other/build_state_crosswalks.py writes.
wqs_jurisdictions <- function(path = "config/jurisdictions.yml") {
  jur <- yaml::read_yaml(path)$jurisdictions
  jur <- Filter(function(j) isTRUE(j$enabled) && !is.null(j$crosswalk), jur)
  data.frame(
    id = names(jur),
    crosswalk = vapply(jur, `[[`, "", "crosswalk"),
    stringsAsFactors = FALSE
  ) |>
    transform(generated = crosswalk == sprintf("data/crosswalks/%s.csv", id))
}

# Criterion IDs and row text of each crosswalk, to tell which changes reach
# the app and how many rows a rebuild changed.
snapshot_crosswalks <- function(jur) {
  lapply(stats::setNames(jur$crosswalk, jur$id), function(p) {
    if (!file.exists(p)) return(list(ids = character(0), lines = character(0)))
    d <- readr::read_csv(p, col_types = readr::cols(.default = "c"), progress = FALSE)
    list(ids = unique(stats::na.omit(d$CRITERION_ID)), lines = readLines(p, warn = FALSE))
  })
}

# CRITERION_ID -> ICIS parameter codes, from the national crosswalk.
criterion_codes <- function(path = NATIONAL_XW) {
  if (!file.exists(path)) return(character(0))
  x <- readr::read_csv(
    path,
    col_types = readr::cols_only(CRITERION_ID = "c", parameter_code = "c"),
    progress = FALSE
  )
  x <- x[!is.na(x$parameter_code) & nzchar(x$parameter_code), ]
  vapply(split(x$parameter_code, x$CRITERION_ID), function(v) paste(sort(unique(v)), collapse = " "), "")
}

rebuild_crosswalks <- function(states) {
  py <- Sys.getenv("PYTHON", unset = "python")
  run <- function(args) {
    out <- suppressWarnings(system2(py, args, stdout = TRUE, stderr = TRUE))
    status <- attr(out, "status") %||% 0L
    if (status != 0) {
      stop(paste(c(paste(py, paste(args, collapse = " "), "failed:"), tail(out, 15)), collapse = "\n"), call. = FALSE)
    }
    out
  }
  wqs_log("Rebuilding the national crosswalk...")
  out <- run("other/build_national_crosswalk.py")
  cat(paste0("  ", utils::head(out[nzchar(out)], 3), collapse = "\n"), "\n")
  if (length(states)) {
    wqs_log("Rebuilding state crosswalks:", paste(states, collapse = ", "))
    out <- run(c("other/build_state_crosswalks.py", states))
    cat(paste0("  ", out[nzchar(out)], collapse = "\n"), "\n")
  }
  invisible(TRUE)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

append_csv <- function(df, path) {
  if (file.exists(path)) {
    prev <- readr::read_csv(path, col_types = readr::cols(.default = "c"), na = "", progress = FALSE)
    df <- dplyr::bind_rows(prev, dplyr::mutate(df, dplyr::across(dplyr::everything(), as.character)))
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(df, path, na = "")
}

# ── Main ──────────────────────────────────────────────────────────────────────

update_wqs <- function(file = NULL,
                       force = identical(Sys.getenv("WQS_FORCE"), "1"),
                       rebuild = !identical(Sys.getenv("WQS_REBUILD"), "0")) {
  wqs_log("=== Criteria update check ===")
  if (is.null(file)) {
    source_url <- find_wqs_url()
    file <- tempfile(fileext = ".xlsx")
    wqs_log("Downloading", source_url)
    curl::curl_download(source_url, file, handle = wqs_handle())
  } else {
    source_url <- normalizePath(file, winslash = "/")
  }
  jur <- wqs_jurisdictions()
  gen_states <- jur$id[jur$generated]

  same_file <- file.exists(WQS_XLSX) &&
    identical(digest::digest(file = file, algo = "sha256"),
              digest::digest(file = WQS_XLSX, algo = "sha256"))
  if (same_file && !force) {
    wqs_log("No change: the spreadsheet matches", WQS_XLSX)
    # A previous run logged changes but could not rebuild: try again.
    if (rebuild && file.exists(WQS_UPDATES_CSV)) {
      upd <- readr::read_csv(WQS_UPDATES_CSV, col_types = readr::cols(.default = "c"), progress = FALSE)
      if (nrow(upd) && identical(upd$crosswalks_rebuilt[nrow(upd)], "FALSE")) {
        wqs_log("The last update's crosswalks were not rebuilt; rebuilding now.")
        rebuild_crosswalks(gen_states)
        upd$crosswalks_rebuilt[nrow(upd)] <- "TRUE"
        readr::write_csv(upd, WQS_UPDATES_CSV, na = "")
      }
    }
    return(invisible(NULL))
  }

  new <- read_wqs_xlsx(file)
  old <- read_wqs_csv()
  old_report <- tryCatch(read_wqs_xlsx(WQS_XLSX)$report_date, error = function(e) NA_character_)
  missing_cols <- setdiff(names(old), names(new$criteria))
  if (length(missing_cols)) {
    stop("The new spreadsheet is missing columns: ", paste(missing_cols, collapse = ", "),
         ". EPA may have changed its layout; update read_wqs_xlsx().", call. = FALSE)
  }
  if (nrow(new$criteria) < 0.8 * nrow(old)) {
    stop(sprintf(
      "The new spreadsheet has %d criteria, against %d now. Not updating; check the file.",
      nrow(new$criteria), nrow(old)
    ), call. = FALSE)
  }
  wqs_log(sprintf(
    "EPA spreadsheet dated %s (%s criteria); current copy dated %s (%s criteria)",
    new$report_date, format(nrow(new$criteria), big.mark = ","),
    old_report, format(nrow(old), big.mark = ",")
  ))

  changes <- compare_wqs(old, new$criteria)
  wqs_log(sprintf("%d criteria changed: %s", nrow(changes), if (nrow(changes)) {
    paste(names(table(changes$change)), table(changes$change), sep = " ", collapse = ", ")
  } else {
    "none"
  }))

  # Save the new version (git keeps the old one).
  if (!identical(normalizePath(file, mustWork = FALSE), normalizePath(WQS_XLSX, mustWork = FALSE))) {
    file.copy(file, WQS_XLSX, overwrite = TRUE)
  }
  # Same format as before (UTF-8 with BOM, CRLF), so git diffs show only
  # changes.
  txt <- readr::format_csv(new$criteria[, names(old)], na = "", eol = "\r\n")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(enc2utf8(txt))), WQS_CSV)

  before <- snapshot_crosswalks(jur)
  codes_before <- criterion_codes()
  rebuilt <- FALSE
  if (nrow(changes) && rebuild) {
    rebuilt <- tryCatch(
      rebuild_crosswalks(gen_states),
      error = function(e) {
        wqs_log("WARNING: crosswalk rebuild failed. Fix and rerun update_wqs.R.\n", conditionMessage(e))
        FALSE
      }
    )
  }
  after <- snapshot_crosswalks(jur)
  codes_after <- criterion_codes()

  detected <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  update_id <- format(Sys.time(), "%Y%m%d%H%M%S")
  if (nrow(changes)) {
    ids <- function(snap, e) if (e %in% names(snap)) snap[[e]]$ids else NULL
    changes$in_app <- vapply(seq_len(nrow(changes)), function(i) {
      e <- changes$entity[i]
      if (!e %in% jur$id) return(NA)
      any(c(changes$criterion_id[i], changes$old_criterion_id[i]) %in%
            c(ids(before, e), ids(after, e)))
    }, logical(1))
    cc <- c(codes_after, codes_before[setdiff(names(codes_before), names(codes_after))])
    changes$parameter_codes <- unname(ifelse(
      changes$criterion_id %in% names(cc), cc[changes$criterion_id],
      ifelse(changes$old_criterion_id %in% names(cc), cc[changes$old_criterion_id], "")
    ))
    changes <- cbind(
      data.frame(update_id = update_id, detected = detected,
                 epa_report_date = new$report_date, stringsAsFactors = FALSE),
      changes
    )
    append_csv(changes, WQS_CHANGES_CSV)
  }

  # Rows each crosswalk gained and lost.
  xw_rows <- vapply(jur$id, function(e) {
    a <- length(setdiff(after[[e]]$lines, before[[e]]$lines))
    r <- length(setdiff(before[[e]]$lines, after[[e]]$lines))
    if (a + r == 0) "" else sprintf("%s +%d -%d", e, a, r)
  }, "")
  on <- changes[changes$entity %in% jur$id, , drop = FALSE]
  by_jur <- if (nrow(on)) {
    tab <- table(on$entity)
    paste(names(tab), tab, sep = " ", collapse = "; ")
  } else {
    ""
  }
  append_csv(data.frame(
    update_id = update_id,
    detected = detected,
    epa_report_date = new$report_date,
    previous_report_date = old_report,
    source = source_url,
    n_criteria = nrow(new$criteria),
    n_added = sum(changes$change == "added"),
    n_removed = sum(changes$change == "removed"),
    n_revised = sum(changes$change == "revised"),
    n_changed = sum(changes$change == "changed"),
    enabled_jurisdiction_changes = by_jur,
    crosswalk_rows_changed = paste(xw_rows[nzchar(xw_rows)], collapse = "; "),
    crosswalks_rebuilt = if (nrow(changes) && rebuild) rebuilt else NA,
    stringsAsFactors = FALSE
  ), WQS_UPDATES_CSV)

  # ── Summary ─────────────────────────────────────────────────────────────────
  if (nrow(on)) {
    wqs_log("Changes in enabled jurisdictions:")
    for (e in unique(on$entity)) {
      x <- on[on$entity == e, ]
      wqs_log(sprintf(
        "  %s: %d criteria changed, %d of them in the app's crosswalk", e,
        nrow(x), sum(x$in_app, na.rm = TRUE)
      ))
    }
    hand <- intersect(unique(on$entity), jur$id[!jur$generated])
    if (length(hand)) {
      wqs_log(sprintf(
        "  The crosswalk for %s is maintained by hand; apply its changes (see %s).",
        paste(hand, collapse = ", "), WQS_CHANGES_CSV
      ))
    }
    nocode <- on[on$change %in% c("added", "revised") & on$parameter_codes == "" &
                   on$entity %in% jur$id[jur$generated], ]
    if (nrow(nocode)) {
      wqs_log(sprintf(
        "  %d new criteria have no ICIS parameter code (unmatched pollutant names): %s",
        nrow(nocode), paste(utils::head(unique(nocode$pollutant), 10), collapse = "; ")
      ))
    }
  }
  if (any(nzchar(xw_rows))) {
    wqs_log("Crosswalk rows changed:", paste(xw_rows[nzchar(xw_rows)], collapse = "; "))
    wqs_log("Review with `git diff data/crosswalks`, then redeploy the app.")
  }
  wqs_log("=== Criteria update check complete ===")
  invisible(changes)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  update_wqs(file = if (length(args)) args[1] else NULL)
}
