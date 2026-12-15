# =============================================================================
# update_attains.R
#
# Matches every outfall of the enabled jurisdictions to its receiving water
# in ATTAINS (assessment unit, water type, designated uses) and writes the
# result to the outfall_waters table of the app's SQLite file. The app uses
# it to fill in the Water Type when a permit is picked. See R/attains.R for
# how the match is made.
#
# Usage (from the repository root, after refresh_db.R has written the
# facilities and permitted_features tables):
#   Rscript update_attains.R
#
# refresh_db.R runs this at the end of every refresh. Outfalls whose
# location has not changed keep their match for ATTAINS_MAX_AGE_DAYS (90 by
# default); ATTAINS_FORCE=1 re-matches everything.
#
# Each state's assessment units (water type, use class, designated uses)
# are downloaded from Expert Query in one call per state and kept in the
# attains_units table, which the app also reads.
#
# Environment:
#   ATTAINS_API_KEY   free key from https://api.data.gov/signup (also read
#   or attains_api_key  as attains_api_key). Without one the public DEMO_KEY
#                     is used, which runs out after a few dozen calls;
#                     water types are then guessed from the unit names.
#   PR_RP_SQLITE      SQLite file (default data/pr_rp.sqlite)
#
# Dependencies: DBI, RSQLite, dplyr, httr, jsonlite, yaml
# =============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
})
source("R/attains.R")
source("R/jurisdictions.R")

attains_log <- function(...) {
  cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), ..., "\n")
  flush.console()
}

update_attains <- function(
  sqlite = Sys.getenv("PR_RP_SQLITE", unset = "data/pr_rp.sqlite"),
  config = "config/jurisdictions.yml",
  force = identical(Sys.getenv("ATTAINS_FORCE"), "1"),
  max_age_days = as.numeric(Sys.getenv("ATTAINS_MAX_AGE_DAYS", unset = "90"))
) {
  attains_log("=== Receiving waters from ATTAINS ===")
  if (!attains_has_key()) {
    attains_log(
      "No ATTAINS_API_KEY (or attains_api_key) set; using DEMO_KEY. Water types",
      "and use names may be missing (free key: https://api.data.gov/signup)."
    )
  }
  cfg <- load_jurisdiction_config(config)
  ids <- Filter(function(id) {
    !is.null(jurisdiction_settings(cfg, id)$settings$attains$water_type_rules)
  }, enabled_jurisdictions(cfg))
  prefixes <- unlist(lapply(ids, function(id) {
    toupper(unlist(cfg$jurisdictions[[id]]$permit_prefixes))
  }))

  con <- dbConnect(RSQLite::SQLite(), sqlite)
  on.exit(dbDisconnect(con), add = TRUE)
  need <- c("facilities", "permitted_features")
  if (!all(need %in% dbListTables(con))) {
    stop(sqlite, " has no facilities/permitted_features tables; run refresh_db.R first.")
  }
  feat <- dbGetQuery(con, "SELECT * FROM permitted_features")
  fac <- dbGetQuery(con, "SELECT permit_id, fac_lat, fac_long FROM facilities")
  feat <- feat %>%
    filter(toupper(substr(permit_id, 1, 2)) %in% prefixes) %>%
    left_join(fac, by = "permit_id") %>%
    mutate(
      feat_lat = as.numeric(feat_lat),
      feat_long = as.numeric(feat_long),
      has_own = !is.na(feat_lat) & !is.na(feat_long) &
        feat_lat != 0 & feat_long != 0,
      lat = round(ifelse(has_own, feat_lat, as.numeric(fac_lat)), 6),
      lon = round(ifelse(has_own, feat_long, as.numeric(fac_long)), 6),
      location_source = ifelse(has_own, "ICIS outfall", "ICIS facility"),
      icis_water_body = coalesce(
        na_if(state_water_body_name, ""),
        na_if(water_body_name, "")
      ),
      state = toupper(substr(permit_id, 1, 2))
    ) %>%
    distinct(permit_id, perm_feature_nmbr, .keep_all = TRUE)
  attains_log(sprintf(
    "%d outfalls in %s; %d have their own location in ICIS",
    nrow(feat), paste(ids, collapse = ", "), sum(feat$has_own)
  ))

  # Water types, use classes and designated uses of every assessment unit
  # in these states (Expert Query, one download per state), kept in
  # attains_units and refreshed after max_age_days.
  units <- refresh_attains_units(con, unique(feat$state), force, max_age_days)

  # Reuse earlier matches for outfalls that have not moved.
  old <- if ("outfall_waters" %in% dbListTables(con) && !force) {
    dbGetQuery(con, "SELECT * FROM outfall_waters")
  }
  keep <- NULL
  todo <- feat
  if (!is.null(old) && nrow(old)) {
    fresh <- old %>%
      filter(as.Date(matched_on) >= Sys.Date() - max_age_days) %>%
      mutate(lat = round(as.numeric(lat), 6), lon = round(as.numeric(lon), 6))
    keep <- feat %>%
      select(permit_id, perm_feature_nmbr, lat, lon) %>%
      inner_join(fresh, by = c("permit_id", "perm_feature_nmbr", "lat", "lon"))
    todo <- anti_join(feat, keep, by = c("permit_id", "perm_feature_nmbr"))
    attains_log(sprintf("%d unchanged matches kept; %d to match", nrow(keep), nrow(todo)))
    # Kept matches take the latest uses from attains_units.
    if (nrow(keep) && !is.null(units)) {
      i <- match(keep$assessmentunitidentifier, units$assessmentunitidentifier)
      hit <- !is.na(i)
      for (k in c("water_types", "water", "use_class", "uses", "use_groups",
                  "water_source")) {
        keep[[k]][hit] <- units[[k]][i[hit]]
      }
    }
  }

  matched <- NULL
  if (nrow(todo)) {
    # One lookup per distinct location and ICIS name: outfalls placed at the
    # facility share a location.
    locs <- todo %>% distinct(lat, lon, state, icis_water_body)
    attains_log(sprintf("Matching %d locations...", nrow(locs)))
    res <- vector("list", nrow(locs))
    for (i in seq_len(nrow(locs))) {
      res[[i]] <- tryCatch(
        match_receiving_water(locs$lon[i], locs$lat[i], locs$state[i],
                              locs$icis_water_body[i], units = units),
        error = function(e) {
          attains_log(sprintf("  %.5f, %.5f: %s", locs$lat[i], locs$lon[i],
                              conditionMessage(e)))
          NULL
        }
      )
      if (i %% 100 == 0) attains_log(sprintf("  %d of %d", i, nrow(locs)))
    }
    ok <- !vapply(res, is.null, logical(1))
    locs <- cbind(locs[ok, , drop = FALSE], do.call(rbind, res[ok]))
    locs <- add_unit_details(locs, units)
    matched <- todo %>%
      select(permit_id, perm_feature_nmbr, perm_feature_type_code, lat, lon,
             location_source, state, icis_water_body) %>%
      inner_join(locs, by = c("lat", "lon", "state", "icis_water_body")) %>%
      mutate(matched_on = format(Sys.Date()))
  }

  out <- bind_rows(keep, matched) %>%
    select(-any_of("state")) %>%
    arrange(permit_id, perm_feature_nmbr)
  dbWriteTable(con, "outfall_waters", out, overwrite = TRUE)
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_ow_permit ON outfall_waters (permit_id)")

  found <- !is.na(out$assessmentunitidentifier)
  attains_log(sprintf(
    "outfall_waters: %d outfalls, %d matched (%d by location and ICIS name), %d with no unit nearby",
    nrow(out), sum(found), sum(out$match_method == "location and ICIS name", na.rm = TRUE),
    sum(!found)
  ))
  attains_log(sprintf(
    "  %d matched units have a different name than ICIS's water body; %d water types guessed from names",
    sum(out$name_check %in% c(0, FALSE), na.rm = TRUE),
    sum(out$water_source == "guessed from the unit name", na.rm = TRUE)
  ))
  invisible(out)
}

# Download each state's assessment units from Expert Query when they are
# missing or older than max_age_days, and return the units of `states`.
# A failed download keeps the state's previous rows.
refresh_attains_units <- function(con, states, force, max_age_days) {
  have <- if ("attains_units" %in% dbListTables(con)) {
    dbGetQuery(con, "SELECT state, MIN(downloaded_on) AS d FROM attains_units GROUP BY state")
  } else {
    data.frame(state = character(0), d = character(0))
  }
  stale <- states[!(states %in% have$state[as.Date(have$d) >= Sys.Date() - max_age_days])]
  if (force) stale <- states
  for (st in stale) {
    attains_log(sprintf("Downloading %s assessments from Expert Query...", st))
    u <- tryCatch(
      summarize_units(expert_query_assessments(st), st),
      error = function(e) {
        attains_log("  ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(u) || !nrow(u)) next
    if ("attains_units" %in% dbListTables(con)) {
      dbExecute(con, "DELETE FROM attains_units WHERE state = ?", params = list(st))
      dbWriteTable(con, "attains_units", u, append = TRUE)
    } else {
      dbWriteTable(con, "attains_units", u)
    }
    attains_log(sprintf(
      "  %s: %d units, %d with a use class, %d marine, %d with a drinking water use",
      st, nrow(u), sum(!is.na(u$use_class)), sum(u$water %in% "marine"),
      sum(grepl("drinking_water", u$use_groups))
    ))
  }
  if (!"attains_units" %in% dbListTables(con)) return(NULL)
  dbGetQuery(
    con,
    sprintf("SELECT * FROM attains_units WHERE state IN (%s)",
            paste(rep("?", length(states)), collapse = ",")),
    params = as.list(states)
  )
}

if (sys.nframe() == 0L) update_attains()
