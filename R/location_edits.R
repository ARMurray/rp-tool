# Outfall and facility location edits, shared through the sewershed
# submissions database (PostgreSQL; tables outfall_locations and
# facility_locations, created by sewershed_plus's db/004_outfall_locations.sql
# and db/005_facility_locations.sql).
#
# When a permit writer drags an outfall to its discharge point (or the
# facility to its location) and saves it, a row is added; nothing is updated
# or deleted, so every outfall and facility keeps its history. The current
# location is the latest row. A row with no new_x/new_y puts it back at its
# ICIS location.
#
# Login, from environment variables (never in code):
#   On Posit Connect, the same variables as the sewershed map:
#     DBNAME, HOST, DBPORT (default 5432), DBUSERNAME, DBPASSWORD
#   Locally, the sewershed_plus .Renviron names:
#     posit_swr_host, posit_swr_port, posit_swr_dbname, posit_swr_user,
#     posit_swr_password
#   Optional schema (DBSCHEMA or posit_swr_schema); without it the app finds
#   the schema that holds the table.
# With none of these set, outfall moves are kept for the session only.

LOCATION_TABLE <- "outfall_locations"
FACILITY_LOCATION_TABLE <- "facility_locations"

# Connection settings, or NULL when none are set.
location_db_settings <- function() {
  e <- function(n) Sys.getenv(n, "")
  if (all(nzchar(c(e("DBNAME"), e("HOST"), e("DBUSERNAME"), e("DBPASSWORD"))))) {
    return(list(
      host = e("HOST"), port = if (nzchar(e("DBPORT"))) e("DBPORT") else "5432",
      dbname = e("DBNAME"), user = e("DBUSERNAME"), password = e("DBPASSWORD"),
      schema = e("DBSCHEMA")
    ))
  }
  p <- function(n) e(paste0("posit_swr_", n))
  if (all(nzchar(c(p("host"), p("dbname"), p("user"), p("password"))))) {
    return(list(
      host = p("host"), port = if (nzchar(p("port"))) p("port") else "5432",
      dbname = p("dbname"), user = p("user"), password = p("password"),
      schema = p("schema")
    ))
  }
  NULL
}

location_db_connect <- function(cfg) {
  if (!requireNamespace("RPostgres", quietly = TRUE)) {
    stop("the RPostgres package is not installed", call. = FALSE)
  }
  DBI::dbConnect(
    RPostgres::Postgres(),
    host = cfg$host, port = as.integer(cfg$port), dbname = cfg$dbname,
    user = cfg$user, password = cfg$password, connect_timeout = 10
  )
}

# The table's full name. Without a schema setting, the schema is looked up:
# on the live database the table is in "submissions", which an
# administrator's login may not have on its search_path.
location_table_sql <- function(con, cfg, table = LOCATION_TABLE) {
  schema <- cfg$schema %||% ""
  if (!nzchar(schema)) {
    found <- DBI::dbGetQuery(con, "
      SELECT n.nspname AS schema
      FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
      WHERE c.relname = $1 AND c.relkind IN ('r', 'p')
      ORDER BY (n.nspname = ANY (current_schemas(false))) DESC, n.nspname",
      params = list(table)
    )$schema
    if (!length(found)) {
      stop(sprintf(
        "there is no %s table in the database %s yet (run db/run_sql.R in sewershed_plus)",
        table, cfg$dbname
      ), call. = FALSE)
    }
    schema <- found[1]
  }
  as.character(DBI::dbQuoteIdentifier(con, DBI::Id(schema = schema, table = table)))
}

# Latest edit per outfall of one permit: perm_feature_nmbr, new_x, new_y
# (NA when it was put back at its ICIS location), contributor, note,
# submitdatetime. Zero rows when there are none.
load_location_edits <- function(cfg, permit_id) {
  con <- location_db_connect(cfg)
  on.exit(DBI::dbDisconnect(con))
  tbl <- location_table_sql(con, cfg)
  DBI::dbGetQuery(con, paste0(
    "SELECT DISTINCT ON (perm_feature_nmbr)
            id, perm_feature_nmbr, new_x, new_y, contributor, note, submitdatetime
     FROM ", tbl, "
     WHERE npdes_id = $1
     ORDER BY perm_feature_nmbr, submitdatetime DESC, id DESC"
  ), params = list(permit_id))
}

# Save one edit. new_lat/new_lon NA: back to the ICIS location. Returns the
# row's id and submitdatetime.
save_location_edit <- function(cfg, permit_id, perm_feature_nmbr, old_lat, old_lon,
                               old_source, new_lat, new_lon, contributor, note = NA) {
  num <- function(x) if (is.null(x) || !length(x) || is.na(x)) NA_real_ else as.numeric(x)
  txt <- function(x) {
    if (is.null(x) || !length(x) || is.na(x) || !nzchar(trimws(x))) NA_character_ else
      substr(trimws(as.character(x)), 1, 2000)
  }
  con <- location_db_connect(cfg)
  on.exit(DBI::dbDisconnect(con))
  tbl <- location_table_sql(con, cfg)
  DBI::dbGetQuery(con, paste0(
    "INSERT INTO ", tbl, "
       (npdes_id, perm_feature_nmbr, old_x, old_y, old_source, new_x, new_y,
        source_app, contributor, note)
     VALUES ($1, $2, $3, $4, $5, $6, $7, 'rp-tool', $8, $9)
     RETURNING id, submitdatetime"
  ), params = list(
    permit_id, as.character(perm_feature_nmbr), num(old_lon), num(old_lat),
    txt(old_source), num(new_lon), num(new_lat), txt(contributor) %|na|% "unknown",
    txt(note)
  ))
}

`%|na|%` <- function(x, y) if (is.na(x)) y else x

# Latest edit of one permit's facility: new_x, new_y (NA when it was put
# back at its ICIS location), contributor, note, submitdatetime. Zero rows
# when there is none.
load_facility_edit <- function(cfg, permit_id) {
  con <- location_db_connect(cfg)
  on.exit(DBI::dbDisconnect(con))
  tbl <- location_table_sql(con, cfg, FACILITY_LOCATION_TABLE)
  DBI::dbGetQuery(con, paste0(
    "SELECT id, new_x, new_y, contributor, note, submitdatetime
     FROM ", tbl, "
     WHERE npdes_id = $1
     ORDER BY submitdatetime DESC, id DESC
     LIMIT 1"
  ), params = list(permit_id))
}

# Save one facility edit. new_lat/new_lon NA: back to the ICIS location.
# Returns the row's id and submitdatetime.
save_facility_edit <- function(cfg, permit_id, old_lat, old_lon, old_source,
                               new_lat, new_lon, contributor, note = NA) {
  num <- function(x) if (is.null(x) || !length(x) || is.na(x)) NA_real_ else as.numeric(x)
  txt <- function(x) {
    if (is.null(x) || !length(x) || is.na(x) || !nzchar(trimws(x))) NA_character_ else
      substr(trimws(as.character(x)), 1, 2000)
  }
  con <- location_db_connect(cfg)
  on.exit(DBI::dbDisconnect(con))
  tbl <- location_table_sql(con, cfg, FACILITY_LOCATION_TABLE)
  DBI::dbGetQuery(con, paste0(
    "INSERT INTO ", tbl, "
       (npdes_id, old_x, old_y, old_source, new_x, new_y, source_app, contributor, note)
     VALUES ($1, $2, $3, $4, $5, $6, 'rp-tool', $7, $8)
     RETURNING id, submitdatetime"
  ), params = list(
    permit_id, num(old_lon), num(old_lat), txt(old_source), num(new_lon), num(new_lat),
    txt(contributor) %|na|% "unknown", txt(note)
  ))
}

# The facility as the map shows it: its ICIS location, or the saved edit
# (from load_facility_edit()). list(lat, lon, source, edit_by, edit_on,
# edit_note, moved); source is "ICIS facility" or "Edited", moved is TRUE
# after an unsaved drag.
facility_state <- function(icis_lat, icis_lon, edit = NULL) {
  num <- function(x) suppressWarnings(as.numeric(x %||% NA))
  f <- list(lat = num(icis_lat), lon = num(icis_lon), source = "ICIS facility",
            edit_by = NA_character_, edit_on = NA_character_, edit_note = NA_character_,
            moved = FALSE)
  if (!is.finite(f$lat) || !is.finite(f$lon) || f$lat == 0 || f$lon == 0) {
    f$lat <- NA_real_
    f$lon <- NA_real_
  }
  if (!is.null(edit) && nrow(edit) && !is.na(edit$new_x[1]) && !is.na(edit$new_y[1])) {
    f$lat <- edit$new_y[1]
    f$lon <- edit$new_x[1]
    f$source <- "Edited"
    f$edit_by <- edit$contributor[1]
    f$edit_on <- edit_date(edit$submitdatetime[1])
    f$edit_note <- edit$note[1] %||% NA_character_
  }
  f
}

# Outfalls that ICIS has no location for are drawn at the facility: put them
# where the facility now is, with empty match columns so they are matched
# again. Returns list(outfalls, rows) (rows: the outfalls that moved).
follow_facility <- function(outfalls, fac) {
  if (is.null(outfalls) || !nrow(outfalls) || is.na(fac$lat)) {
    return(list(outfalls = outfalls, rows = integer(0)))
  }
  i <- which(outfalls$location_source %in% "ICIS facility" & !outfalls$moved %in% TRUE)
  i <- i[is.na(outfalls$lat[i]) | is.na(outfalls$lon[i]) |
           outfalls$lat[i] != fac$lat | outfalls$lon[i] != fac$lon]
  if (!length(i)) return(list(outfalls = outfalls, rows = integer(0)))
  outfalls$lat[i] <- fac$lat
  outfalls$lon[i] <- fac$lon
  for (k in intersect(MATCH_COLS, names(outfalls))) outfalls[[k]][i] <- NA
  list(outfalls = outfalls, rows = i)
}

EDIT_COLS <- c("edit_by", "edit_on", "edit_note")

# Put saved locations on a permit's outfalls (from load_permit_outfalls()).
# Moved outfalls get location_source "Edited", who moved them and when, and
# empty match columns so they are matched again where they now are. Always
# adds the edit_* columns.
apply_location_edits <- function(outfalls, edits) {
  if (is.null(outfalls)) return(NULL)
  for (k in EDIT_COLS) {
    if (!k %in% names(outfalls)) outfalls[[k]] <- NA_character_
  }
  if (is.null(edits) || !nrow(edits)) return(outfalls)
  i <- match(outfalls$perm_feature_nmbr, as.character(edits$perm_feature_nmbr))
  hit <- !is.na(i) & !is.na(edits$new_x[i]) & !is.na(edits$new_y[i])
  if (!any(hit)) return(outfalls)
  j <- i[hit]
  outfalls$lat[hit] <- edits$new_y[j]
  outfalls$lon[hit] <- edits$new_x[j]
  outfalls$location_source[hit] <- "Edited"
  outfalls$edit_by[hit] <- edits$contributor[j]
  outfalls$edit_on[hit] <- edit_date(edits$submitdatetime[j])
  outfalls$edit_note[hit] <- edits$note[j]
  for (k in intersect(MATCH_COLS, names(outfalls))) outfalls[[k]][hit] <- NA
  outfalls
}

# "The facility location and 2 outfall locations", for messages.
location_list <- function(facility, n_outfalls) {
  paste(c(
    if (isTRUE(facility)) "The facility location",
    if (n_outfalls == 1) "1 outfall location" else if (n_outfalls > 1) paste(n_outfalls, "outfall locations")
  ), collapse = " and ")
}

# "the facility and outfalls 001, 002", for messages.
moved_list <- function(facility, nmbrs) {
  paste(c(
    if (isTRUE(facility)) "the facility",
    if (length(nmbrs)) paste0("outfall", if (length(nmbrs) > 1) "s", " ", paste(nmbrs, collapse = ", "))
  ), collapse = " and ")
}

# The database returns UTC; show the date where the app runs.
edit_date <- function(t) format(as.POSIXct(t), "%Y-%m-%d", tz = "")
