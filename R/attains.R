# Receiving waters and designated uses from ATTAINS.
#
# ICIS-NPDES does not link an outfall to an ATTAINS assessment unit: its
# state water body code is usually an 8-digit HUC (when filled in at all)
# and the water body name is free text. So each outfall is matched by
# location: the assessment unit polygon that contains the point, or the
# nearest assessment unit line, area or point within a search radius.
# The ICIS water body name is kept as a cross-check.
#
# Three EPA services are used:
#   ATTAINS geospatial service (no key): unit geometry, name and state,
#     for the location match.
#   Expert Query (api.data.gov key): every assessment of a state in one
#     CSV, summarized to one row per unit: water type (river, lake, sound,
#     estuary, ...), use class (filled in by few states; Puerto Rico's SB
#     and SD) and designated uses. The use names are what most states use
#     as use classes ("Aquatic Life - Core summer salmonid habitat",
#     "Cold Water Aquatic Life"). update_attains.R stores this in the
#     attains_units table, so the app needs no key.
#   ATTAINS web services (same key): per-unit fallback for units missing
#     from that table.
# The key is read from ATTAINS_API_KEY or attains_api_key. Without one the
# public DEMO_KEY is used, which allows only a few dozen calls an hour.
#
# Used by update_attains.R (all outfalls, written to the SQLite file) and by
# the app (re-matching an outfall the user moves on the map).

ATTAINS_API <- "https://api.epa.gov/attains/"
EXPERT_QUERY_API <- "https://api.epa.gov/expertquery/api/attains/"
ATTAINS_GIS <- paste0(
  "https://gispub.epa.gov/arcgis/rest/services/OW/ATTAINS_Assessment/",
  "MapServer/"
)
ATTAINS_LAYERS <- c(point = 0, line = 1, area = 2)
ATTAINS_USE_GROUPS <- c(
  drinking_water = "drinkingwater_use",
  ecological = "ecological_use",
  fish_consumption = "fishconsumption_use",
  recreation = "recreation_use",
  cultural = "cultural_use",
  other = "other_use"
)
ATTAINS_RADIUS_M <- 1000
ATTAINS_UA <- "rp-tool receiving water lookup"

# Environment variable names are case-sensitive on Linux (Posit Connect),
# so both spellings are accepted.
attains_key <- function() {
  for (n in c("ATTAINS_API_KEY", "attains_api_key")) {
    key <- Sys.getenv(n)
    if (nzchar(key)) return(key)
  }
  "DEMO_KEY"
}
attains_has_key <- function() attains_key() != "DEMO_KEY"

# ── Expert Query: designated uses for a whole state ──────────────────────────

EQ_USE_GROUPS <- c(
  DRINKINGWATER_USE = "drinking_water", ECOLOGICAL_USE = "ecological",
  FISHCONSUMPTION_USE = "fish_consumption", RECREATION_USE = "recreation",
  CULTURAL_USE = "cultural", OTHER_USE = "other"
)

# Every assessment of one state (one row per unit x use x parameter).
expert_query_assessments <- function(state, timeout = 600) {
  body <- list(
    filters = list(state = list(state)),
    columns = list("assessmentUnitId", "assessmentUnitName", "waterType",
                   "useClassName", "useName", "useGroup"),
    options = list(format = "csv")
  )
  resp <- httr::POST(
    paste0(EXPERT_QUERY_API, "assessments"),
    body = jsonlite::toJSON(body, auto_unbox = TRUE),
    httr::content_type_json(),
    httr::add_headers(`X-Api-Key` = attains_key()),
    httr::timeout(timeout),
    httr::user_agent(ATTAINS_UA)
  )
  code <- httr::status_code(resp)
  if (code != 200) {
    stop("Expert Query request for ", state, " failed: HTTP ", code, " ",
         substr(httr::content(resp, as = "text", encoding = "UTF-8"), 1, 200),
         call. = FALSE)
  }
  readr::read_csv(
    I(httr::content(resp, as = "text", encoding = "UTF-8")),
    col_types = readr::cols(.default = "c"),
    progress = FALSE
  )
}

# One row per assessment unit: water types, fresh or marine, use class,
# designated use names and use groups.
summarize_units <- function(a, state) {
  join <- function(x) {
    x <- sort(unique(x[!is.na(x) & nzchar(x)]))
    if (length(x)) paste(x, collapse = "; ") else NA_character_
  }
  a |>
    dplyr::group_by(assessmentunitidentifier = .data$assessmentUnitId) |>
    dplyr::summarise(
      assessmentunitname = dplyr::first(.data$assessmentUnitName),
      water_types = join(.data$waterType),
      use_class = join(.data$useClassName),
      uses = join(.data$useName),
      use_groups = join(unname(EQ_USE_GROUPS[.data$useGroup])),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      state = state,
      water = vapply(strsplit(dplyr::coalesce(.data$water_types, ""), "; "),
                     attains_water_category, ""),
      # Alaska names its uses "FRESH WATER / ..." and "MARINE WATER / ...".
      water = dplyr::case_when(
        grepl("^MARINE WATER /", .data$uses) ~ "marine",
        grepl("^FRESH WATER /", .data$uses) & is.na(.data$water) ~ "fresh",
        TRUE ~ .data$water
      ),
      water_source = ifelse(is.na(.data$water), NA_character_, "ATTAINS water type"),
      downloaded_on = format(Sys.Date())
    )
}

# Units of the given states from the attains_units table (NULL if absent).
load_attains_units <- function(path, states) {
  if (!file.exists(path) || !length(states)) return(NULL)
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  if (!"attains_units" %in% DBI::dbListTables(con)) return(NULL)
  DBI::dbGetQuery(
    con,
    sprintf("SELECT * FROM attains_units WHERE state IN (%s)",
            paste(rep("?", length(states)), collapse = ",")),
    params = as.list(states)
  )
}

# GET returning parsed JSON; retries rate limits and server errors.
attains_get <- function(url, query, tries = 3, timeout = 60) {
  for (i in seq_len(tries)) {
    resp <- tryCatch(
      httr::GET(
        url,
        query = query,
        httr::timeout(timeout),
        httr::user_agent(ATTAINS_UA)
      ),
      error = function(e) e
    )
    if (inherits(resp, "error")) {
      if (i == tries) stop("ATTAINS request failed: ", conditionMessage(resp))
    } else {
      code <- httr::status_code(resp)
      if (code == 200) {
        txt <- httr::content(resp, as = "text", encoding = "UTF-8")
        return(jsonlite::fromJSON(txt, simplifyVector = FALSE))
      }
      if (code == 401 || code == 403) {
        stop(
          "ATTAINS refused the API key (HTTP ", code, "). Set ATTAINS_API_KEY ",
          "to a key from https://api.data.gov/signup.",
          call. = FALSE
        )
      }
      if (!(code == 429 || code >= 500) || i == tries) {
        stop("ATTAINS request failed: HTTP ", code, call. = FALSE)
      }
    }
    Sys.sleep(2^i)
  }
}

# ── Geometry ──────────────────────────────────────────────────────────────────
# Distances are computed in a local flat projection around the outfall,
# which is accurate to well under a meter at the search radius used here.

to_xy <- function(lon, lat, lon0, lat0) {
  cbind(
    (lon - lon0) * 111320 * cos(lat0 * pi / 180),
    (lat - lat0) * 110574
  )
}

ring_matrix <- function(ring) {
  m <- matrix(unlist(ring), ncol = 2, byrow = TRUE)
  m[, 1:2, drop = FALSE]
}

# Shortest distance from the origin to the segments of a path (n x 2, meters).
path_distance <- function(p) {
  if (nrow(p) == 1) return(sqrt(sum(p[1, ]^2)))
  a <- p[-nrow(p), , drop = FALSE]
  b <- p[-1, , drop = FALSE]
  d <- b - a
  len2 <- rowSums(d^2)
  t <- ifelse(len2 > 0, pmin(1, pmax(0, -rowSums(a * d) / len2)), 0)
  min(sqrt((a[, 1] + t * d[, 1])^2 + (a[, 2] + t * d[, 2])^2))
}

# Even-odd test of the origin against all rings (outer rings and holes).
origin_in_rings <- function(rings) {
  inside <- FALSE
  for (r in rings) {
    x <- r[, 1]
    y <- r[, 2]
    j <- c(length(x), seq_len(length(x) - 1))
    cross <- ((y > 0) != (y[j] > 0)) &
      (0 < (x[j] - x) * (0 - y) / (y[j] - y) + x)
    inside <- xor(inside, sum(cross, na.rm = TRUE) %% 2 == 1)
  }
  inside
}

geometry_distance <- function(g, type, lon, lat) {
  if (is.null(g)) return(NA_real_)
  if (type == "point") {
    return(sqrt(sum(to_xy(g$x, g$y, lon, lat)^2)))
  }
  parts <- if (type == "line") g$paths else g$rings
  xy <- lapply(parts, function(r) {
    m <- ring_matrix(r)
    to_xy(m[, 1], m[, 2], lon, lat)
  })
  if (type == "area" && origin_in_rings(xy)) return(0)
  min(vapply(xy, path_distance, numeric(1)))
}

# ── Matching ──────────────────────────────────────────────────────────────────

ATTAINS_GIS_FIELDS <- c(
  "assessmentunitidentifier", "assessmentunitname", "organizationid",
  "state", "reportingcycle", "waterbodyreportlink", ATTAINS_USE_GROUPS
)

gis_features_df <- function(res, type, lon = NULL, lat = NULL) {
  feats <- res$features
  if (!length(feats)) return(NULL)
  rows <- lapply(feats, function(f) {
    a <- f$attributes
    vals <- lapply(ATTAINS_GIS_FIELDS, function(k) {
      v <- a[[k]]
      if (is.null(v)) NA_character_ else as.character(v)
    })
    names(vals) <- ATTAINS_GIS_FIELDS
    vals$geometry_type <- type
    vals$distance_m <- if (is.null(lon)) {
      NA_real_
    } else {
      geometry_distance(f$geometry, type, lon, lat)
    }
    as.data.frame(vals, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

gis_query <- function(layer, params) {
  attains_get(
    paste0(ATTAINS_GIS, ATTAINS_LAYERS[[layer]], "/query"),
    c(params, list(f = "json"))
  )
}

# Assessment units within radius_m of a point, nearest first.
attains_nearby <- function(lon, lat, radius_m = ATTAINS_RADIUS_M) {
  out <- lapply(names(ATTAINS_LAYERS), function(layer) {
    res <- gis_query(layer, list(
      geometry = sprintf("%.6f,%.6f", lon, lat),
      geometryType = "esriGeometryPoint",
      inSR = 4326,
      spatialRel = "esriSpatialRelIntersects",
      distance = radius_m,
      units = "esriSRUnit_Meter",
      outFields = paste(ATTAINS_GIS_FIELDS, collapse = ","),
      returnGeometry = "true",
      outSR = 4326,
      maxAllowableOffset = 0.00005,
      geometryPrecision = 6
    ))
    if (!is.null(res$error)) {
      stop("ATTAINS geospatial query failed: ", res$error$message, call. = FALSE)
    }
    gis_features_df(res, layer, lon, lat)
  })
  df <- do.call(rbind, out)
  if (is.null(df) || !nrow(df)) return(NULL)
  df <- df[order(df$distance_m), , drop = FALSE]
  df[!duplicated(df$assessmentunitidentifier), , drop = FALSE]
}

# ── Washington grid units ─────────────────────────────────────────────────────
# Washington assesses lakes, Puget Sound and the larger rivers in grid cells
# whose ID is their location: WA47122G4G2_SW is latitude 47 + G/10 + G/100,
# longitude 122 + 4/10 + 2/100 (a 0.01 degree cell), south-west quarter.
# About 1,000 of them (Lake Washington, Lake Sammamish, Lake Roosevelt,
# Padilla, Skagit and Willapa bays, ...) have no geometry in the geospatial
# service, so their cells are rebuilt from the ID. Checked against 99 grid
# units that do have geometry: the cells line up within about 100 m, after
# the small westward shift below.
WA_GRID_ID <- "^WA(\\d{2})(\\d{3})([A-J])(\\d)([A-J])(\\d)_(NW|NE|SW|SE)$"
WA_GRID_SHIFT <- 0.00125   # degrees of longitude, west

# Cell corners (lon/lat) for grid unit IDs; NA rows for other IDs.
wa_grid_cells <- function(ids) {
  m <- regmatches(ids, regexec(WA_GRID_ID, ids))
  t(vapply(m, function(p) {
    if (length(p) != 8) return(rep(NA_real_, 4))
    lat0 <- as.numeric(p[2]) + (utf8ToInt(p[4]) - 65) / 10 +
      (utf8ToInt(p[6]) - 65) / 100 + if (substr(p[8], 1, 1) == "N") 0.005 else 0
    lon0 <- as.numeric(p[3]) + as.numeric(p[5]) / 10 + as.numeric(p[7]) / 100 +
      (if (substr(p[8], 2, 2) == "W") 0.005 else 0) + WA_GRID_SHIFT
    # west, south, east, north (longitudes negative)
    c(-(lon0 + 0.005), lat0, -lon0, lat0 + 0.005)
  }, numeric(4)))
}

# Grid units from the attains_units table within radius_m of a point, as
# candidates shaped like attains_nearby()'s rows.
grid_unit_candidates <- function(units, lon, lat, radius_m) {
  if (is.null(units) || !nrow(units)) return(NULL)
  units <- units[grepl(WA_GRID_ID, units$assessmentunitidentifier), , drop = FALSE]
  if (!nrow(units)) return(NULL)
  b <- wa_grid_cells(units$assessmentunitidentifier)
  # Distance to the cell rectangle (0 inside).
  dx <- pmax(b[, 1] - lon, 0, lon - b[, 3]) * 111320 * cos(lat * pi / 180)
  dy <- pmax(b[, 2] - lat, 0, lat - b[, 4]) * 110574
  d <- sqrt(dx^2 + dy^2)
  keep <- !is.na(d) & d <= radius_m
  if (!any(keep)) return(NULL)
  unit_candidate_rows(units[keep, , drop = FALSE], d[keep])
}

# Rows from the attains_units table shaped like attains_nearby()'s.
unit_candidate_rows <- function(u, distance_m) {
  out <- as.data.frame(
    stats::setNames(rep(list(rep(NA_character_, nrow(u))), length(ATTAINS_GIS_FIELDS)),
                    ATTAINS_GIS_FIELDS),
    stringsAsFactors = FALSE
  )
  out$assessmentunitidentifier <- u$assessmentunitidentifier
  out$assessmentunitname <- u$assessmentunitname
  out$state <- u$state
  out$geometry_type <- "area"
  out$distance_m <- distance_m
  out
}

# Shapes for grid units, in attains_unit_shapes()'s form.
grid_unit_shapes <- function(ids, names = ids) {
  b <- wa_grid_cells(ids)
  lapply(which(!is.na(b[, 1])), function(i) {
    list(id = ids[i], name = names[i], type = "area", parts = list(matrix(
      c(b[i, 1], b[i, 3], b[i, 3], b[i, 1], b[i, 1],
        b[i, 2], b[i, 2], b[i, 4], b[i, 4], b[i, 2]),
      ncol = 2
    )))
  })
}

# ── Washington mainstem units located by HUC12 ───────────────────────────────
# The Columbia and Snake mainstem units (WA170200100306_01_01, "COLUMBIA
# RIVER (LAKE ENTIAT)"; about 80 of them, Lake Roosevelt to Lake Wallula and
# Lower Granite Lake down) have no geometry in the geospatial service. Their
# ID holds the HUC12 watershed the reach runs through, so they are found
# through USGS's Watershed Boundary Dataset. The watershed also holds every
# creek that drains to the river there, so such a unit counts only when its
# name agrees with ICIS's, and ranks with the watershed units (after any
# other unit that agrees).
WA_HUC_UNIT_ID <- "^WA(\\d{12})_\\d{2}_\\d{2}$"
WBD_HUC12_QUERY <- "https://hydro.nationalmap.gov/arcgis/rest/services/wbd/MapServer/6/query"

wbd_huc12_query <- function(hucs, params = list()) {
  res <- attains_get(WBD_HUC12_QUERY, c(list(
    where = sprintf("huc12 IN (%s)", paste0("'", unique(hucs), "'", collapse = ",")),
    outFields = "huc12,name",
    returnGeometry = "true",
    outSR = 4326,
    maxAllowableOffset = 0.0002,
    geometryPrecision = 5,
    f = "json"
  ), params))
  if (!is.null(res$error)) {
    stop("Watershed Boundary Dataset query failed: ", res$error$message, call. = FALSE)
  }
  res$features
}

# HUC12-located units within radius_m of a point whose name agrees with
# icis_name, as candidates shaped like attains_nearby()'s rows.
huc_unit_candidates <- function(units, lon, lat, radius_m, icis_name = NA) {
  if (is.null(units) || !nrow(units) || length(icis_name) != 1 || is.na(icis_name)) {
    return(NULL)
  }
  u <- units[grepl(WA_HUC_UNIT_ID, units$assessmentunitidentifier), , drop = FALSE]
  if (!nrow(u)) return(NULL)
  u <- u[vapply(u$assessmentunitname, function(n) isTRUE(names_agree(icis_name, n)),
                logical(1)), , drop = FALSE]
  if (!nrow(u)) return(NULL)
  huc <- sub(WA_HUC_UNIT_ID, "\\1", u$assessmentunitidentifier)
  feats <- tryCatch(
    wbd_huc12_query(huc, list(
      geometry = sprintf("%.6f,%.6f", lon, lat),
      geometryType = "esriGeometryPoint",
      inSR = 4326,
      spatialRel = "esriSpatialRelIntersects",
      distance = radius_m,
      units = "esriSRUnit_Meter"
    )),
    error = function(e) {
      warning("Watershed boundaries unavailable: ", conditionMessage(e), call. = FALSE)
      NULL
    }
  )
  if (!length(feats)) return(NULL)
  got <- vapply(feats, function(f) as.character(f$attributes$huc12), "")
  d <- vapply(feats, function(f) geometry_distance(f$geometry, "area", lon, lat), 0)
  i <- match(huc, got)
  keep <- !is.na(i)
  if (!any(keep)) return(NULL)
  unit_candidate_rows(u[keep, , drop = FALSE], d[i[keep]])
}

# Watershed outlines for HUC12-located units, in attains_unit_shapes()'s form
# (type "watershed": drawn as an outline, not as the water itself).
huc_unit_shapes <- function(ids) {
  ids <- ids[grepl(WA_HUC_UNIT_ID, ids)]
  if (!length(ids)) return(list())
  huc <- sub(WA_HUC_UNIT_ID, "\\1", ids)
  feats <- wbd_huc12_query(huc)
  out <- list()
  for (f in feats) {
    for (id in ids[huc == f$attributes$huc12]) {
      out[[length(out) + 1]] <- list(
        id = id,
        name = sprintf("No ATTAINS geometry; HUC12 watershed %s (%s)",
                       f$attributes$huc12, f$attributes$name),
        type = "watershed",
        parts = lapply(f$geometry$rings, ring_matrix)
      )
    }
  }
  out
}

# attains_nearby() plus units that have no geometry of their own: Washington
# grid units, and (when their name agrees with icis_name) HUC12-located units.
nearby_units <- function(lon, lat, radius_m, units = NULL, icis_name = NA) {
  gis <- attains_nearby(lon, lat, radius_m)
  extra <- rbind(
    grid_unit_candidates(units, lon, lat, radius_m),
    huc_unit_candidates(units, lon, lat, radius_m, icis_name)
  )
  if (!is.null(extra) && !is.null(gis)) {
    extra <- extra[!extra$assessmentunitidentifier %in% gis$assessmentunitidentifier, ,
                   drop = FALSE]
  }
  df <- rbind(gis, extra)
  if (is.null(df) || !nrow(df)) return(NULL)
  df[order(df$distance_m), , drop = FALSE]
}

# Watershed units cover every small stream of a HUC12 that has no unit of
# its own (Oregon: "HUC12 Name: Balch Creek-Willamette River",
# OR_WS_...). They contain every outfall, so they are the last choice.
WATERSHED_UNIT <- list(name = "^HUC\\s*\\d*\\s*NAME\\s*:", id = "_WS_")
is_watershed_unit <- function(cands) {
  grepl(WATERSHED_UNIT$name, cands$assessmentunitname, ignore.case = TRUE) |
    grepl(WATERSHED_UNIT$id, cands$assessmentunitidentifier, fixed = TRUE) |
    grepl(WA_HUC_UNIT_ID, cands$assessmentunitidentifier)
}
# A river, lake or estuary unit this close beats the watershed unit that
# contains the outfall.
WATERSHED_YIELD_M <- 100

# Pick one unit (candidates come sorted by distance):
#   1. the jurisdiction's own units (rivers on a state line have units from
#      both states);
#   2. the nearest unit whose name agrees with the ICIS water body name, if
#      any is in range (ICIS locations are often the plant, not the end of
#      the pipe, so the nearest water can be a creek beside the plant);
#   3. otherwise the nearest unit. A unit whose area contains the point wins
#      over a nearer line only if the line is more than 25 m away (a river
#      inside a larger lake or estuary unit).
# Watershed units take part in 2 and 3 only when no other unit is within
# WATERSHED_YIELD_M or agrees with the ICIS name.
# require_name: only units whose name agrees with ICIS's (the wider search,
# where the nearest unit is usually a different water).
choose_unit <- function(cands, state = NULL, icis_name = NA, require_name = FALSE) {
  if (is.null(cands) || !nrow(cands)) return(NULL)
  if (!is.null(state) && any(cands$state %in% state)) {
    cands <- cands[cands$state %in% state, , drop = FALSE]
  }
  agree <- vapply(cands$assessmentunitname, function(n) {
    isTRUE(names_agree(icis_name, n))
  }, logical(1))
  if (require_name) {
    if (!any(agree)) return(NULL)
    cands <- cands[agree, , drop = FALSE]
    agree <- agree[agree]
  }
  ws <- is_watershed_unit(cands)
  pick <- function(i, method) {
    list(chosen = cands[i, ], others = cands[-i, , drop = FALSE], method = method)
  }
  nearest <- function(ok) {
    inside <- ok & cands$geometry_type == "area" & cands$distance_m == 0
    nearest_line <- suppressWarnings(min(cands$distance_m[ok & !inside]))
    if (any(inside) && nearest_line > 25) which(inside)[1] else which(ok)[1]
  }
  if (any(agree & !ws)) return(pick(which(agree & !ws)[1], "location and ICIS name"))
  close <- !ws & cands$distance_m <= WATERSHED_YIELD_M
  if (any(close)) return(pick(nearest(close), "location"))
  if (any(agree)) return(pick(which(agree)[1], "location and ICIS name"))
  if (any(ws & cands$geometry_type == "area" & cands$distance_m == 0)) {
    return(pick(which(ws & cands$distance_m == 0)[1], "location (watershed unit)"))
  }
  pick(nearest(rep(TRUE, nrow(cands))), "location")
}

# ── Unit details (water types and designated uses) ───────────────────────────

attains_water_category <- function(codes) {
  codes <- toupper(codes[!is.na(codes) & nzchar(codes)])
  if (!length(codes)) return(NA_character_)
  salt <- grepl(
    "ESTUAR|BAY|SOUND|COAST|OCEAN|HARBOR|INLET|LAGOON|TIDAL|GULF|MARINE|STRAIT",
    codes
  ) & !grepl("FRESHWATER|GREAT LAKES", codes)
  if (any(salt)) "marine" else "fresh"
}

# Water types and designated use names for assessment units, looked up in
# batches per organization. units: data frame with assessmentunitidentifier
# and organizationid. Returns one row per unit.
attains_unit_details <- function(units, batch = 25) {
  units <- unique(units[, c("assessmentunitidentifier", "organizationid")])
  units <- units[!is.na(units$assessmentunitidentifier), , drop = FALSE]
  if (!nrow(units)) return(NULL)
  key <- attains_key()
  rows <- list()
  for (org in unique(units$organizationid)) {
    ids <- units$assessmentunitidentifier[units$organizationid == org]
    for (chunk in split(ids, ceiling(seq_along(ids) / batch))) {
      id_str <- paste(chunk, collapse = ",")
      au <- attains_get(paste0(ATTAINS_API, "assessmentUnits"), list(
        assessmentUnitIdentifier = id_str,
        organizationId = org,
        api_key = key
      ))
      info <- list()
      for (it in au$items) {
        for (a in it$assessmentUnits) {
          info[[a$assessmentUnitIdentifier]] <- list(
            water_types = paste(
              unique(vapply(a$waterTypes, function(w) w$waterTypeCode %||% "", "")),
              collapse = "; "
            ),
            use_class = a$useClass$useClassName %||% NA_character_
          )
        }
      }
      as <- attains_get(paste0(ATTAINS_API, "assessments"), list(
        organizationId = org,
        assessmentUnitIdentifier = id_str,
        api_key = key
      ))
      for (it in as$items) {
        for (a in it$assessments) {
          id <- a$assessmentUnitIdentifier
          uses <- unique(vapply(a$useAttainments, function(u) u$useName %||% "", ""))
          info[[id]]$uses <- paste(sort(uses[nzchar(uses)]), collapse = "; ")
          info[[id]]$cycle <- it$reportingCycleText %||% NA_character_
        }
      }
      for (id in chunk) {
        x <- info[[id]] %||% list()
        rows[[length(rows) + 1]] <- data.frame(
          assessmentunitidentifier = id,
          water_types = x$water_types %||% NA_character_,
          water = attains_water_category(strsplit(x$water_types %||% "", "; ")[[1]]),
          use_class = x$use_class %||% NA_character_,
          uses = x$uses %||% NA_character_,
          cycle = x$cycle %||% NA_character_,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  do.call(rbind, rows)
}

# ── Outfall matching ──────────────────────────────────────────────────────────

# Rough check that the ICIS water body name and the unit name refer to the
# same water: they share a word other than generic ones.
NAME_STOPWORDS <- c(
  "RIVER", "CREEK", "LAKE", "BAY", "SOUND", "THE", "OF", "TO", "AND", "NORTH",
  "SOUTH", "EAST", "WEST", "FORK", "TRIBUTARY", "TRIB", "UNNAMED", "R", "CR",
  "RIO", "DE", "LA", "EL", "DEL", "VIA", "DITCH", "INLET", "HARBOR", "CANAL",
  "MAIN", "STEM", "UPPER", "LOWER", "MIDDLE", "SECTION", "RM"
)
name_words <- function(x) {
  w <- strsplit(toupper(gsub("[^A-Za-z ]", " ", x %||% "")), "\\s+")[[1]]
  setdiff(w[nchar(w) > 2], NAME_STOPWORDS)
}
names_agree <- function(icis_name, unit_name) {
  if (length(icis_name) != 1 || is.na(icis_name) || is.na(unit_name)) return(NA)
  a <- name_words(icis_name)
  if (!length(a)) return(NA)
  length(intersect(a, name_words(unit_name))) > 0
}

# Match one location. Searches radius_m[1]; if nothing is in range, the
# wider radius, where only a unit whose name agrees with ICIS's counts (the
# nearest unit 3 km away is usually another water: a tributary of the
# river the plant discharges to). Returns a one-row data frame (unit NA
# when nothing is found). units: the attains_units table, for Washington
# grid units without geometry.
match_receiving_water <- function(lon, lat, state = NULL, icis_name = NA,
                                  radius_m = c(ATTAINS_RADIUS_M, 5000),
                                  units = NULL) {
  pick <- NULL
  if (!is.na(lon) && !is.na(lat)) {
    for (k in seq_along(radius_m)) {
      pick <- choose_unit(nearby_units(lon, lat, radius_m[k], units, icis_name), state,
                          icis_name, require_name = k > 1)
      if (!is.null(pick)) break
    }
  }
  if (is.null(pick)) {
    return(data.frame(
      assessmentunitidentifier = NA_character_, assessmentunitname = NA_character_,
      organizationid = NA_character_, unit_state = NA_character_,
      reportingcycle = NA_character_, waterbodyreportlink = NA_character_,
      geometry_type = NA_character_, distance_m = NA_real_,
      use_groups = NA_character_, nearby = NA_character_,
      match_method = sprintf("none within %s m", format(radius_m[1], big.mark = ",")),
      name_check = NA,
      stringsAsFactors = FALSE
    ))
  }
  ch <- pick$chosen
  groups <- names(ATTAINS_USE_GROUPS)[
    !is.na(unlist(ch[ATTAINS_USE_GROUPS]))
  ]
  oth <- pick$others[pick$others$assessmentunitname != ch$assessmentunitname, ,
                     drop = FALSE]
  oth <- utils::head(oth[!duplicated(oth$assessmentunitname), , drop = FALSE], 3)
  data.frame(
    assessmentunitidentifier = ch$assessmentunitidentifier,
    assessmentunitname = ch$assessmentunitname,
    organizationid = ch$organizationid,
    unit_state = ch$state,
    reportingcycle = ch$reportingcycle,
    waterbodyreportlink = ch$waterbodyreportlink,
    geometry_type = ch$geometry_type,
    distance_m = round(ch$distance_m),
    use_groups = paste(groups, collapse = "; "),
    nearby = if (nrow(oth)) {
      paste(sprintf("%s (%d m)", oth$assessmentunitname, round(oth$distance_m)),
            collapse = "; ")
    } else {
      NA_character_
    },
    match_method = pick$method,
    name_check = names_agree(icis_name, ch$assessmentunitname),
    stringsAsFactors = FALSE
  )
}

DETAIL_COLS <- c("water_types", "water", "use_class", "uses", "cycle",
                 "water_source")

# Adds water_types, water, use_class, uses (and use_groups) to matched rows,
# from `units` (the attains_units table) where the unit is in it, otherwise
# from the ATTAINS web services.
add_unit_details <- function(m, units = NULL) {
  m <- m[, setdiff(names(m), DETAIL_COLS), drop = FALSE]
  for (k in DETAIL_COLS) m[[k]] <- NA_character_
  has <- !is.na(m$assessmentunitidentifier)
  if (!is.null(units) && nrow(units)) {
    i <- match(m$assessmentunitidentifier, units$assessmentunitidentifier)
    hit <- has & !is.na(i)
    for (k in c("water_types", "water", "use_class", "uses", "water_source")) {
      m[[k]][hit] <- units[[k]][i[hit]]
    }
    # Use groups from the assessments beat the map service's summary.
    m$use_groups[hit & !is.na(units$use_groups[i])] <-
      units$use_groups[i[hit & !is.na(units$use_groups[i])]]
  }
  missing <- has & is.na(m$uses) & is.na(m$water)
  det <- if (any(missing)) {
    tryCatch(
      attains_unit_details(m[missing, , drop = FALSE]),
      error = function(e) {
        warning("ATTAINS unit details unavailable: ", conditionMessage(e),
                call. = FALSE)
        NULL
      }
    )
  }
  if (!is.null(det) && nrow(det)) {
    i <- match(m$assessmentunitidentifier, det$assessmentunitidentifier)
    hit <- missing & !is.na(i)
    for (k in c("water_types", "water", "use_class", "uses", "cycle")) {
      m[[k]][hit] <- det[[k]][i[hit]]
    }
    m$water_source[hit & !is.na(m$water)] <- "ATTAINS water type"
  }
  # Without the water types (no key, or the services are down), guess fresh
  # or marine from the unit name, and say so.
  guess <- has & is.na(m$water)
  nm <- m$assessmentunitname[guess]
  if (!any(guess)) return(m)
  m$water[guess] <- ifelse(
    grepl(MARINE_NAME_PATTERN, nm, ignore.case = TRUE) &
      !grepl(FRESH_NAME_PATTERN, nm, ignore.case = TRUE),
    "marine", "fresh"
  )
  m$water_source[guess] <- "guessed from the unit name"
  m
}

# A fresh-water word wins over a marine one ("Fairweather Bay Creek").
FRESH_NAME_PATTERN <- paste0(
  "\\b(CREEK|RIVER|LAKE|STREAM|BROOK|RESERVOIR|POND|WASTEWAY|DITCH|RUN|",
  "RIO|QUEBRADA|LAGO|EMBALSE)\\b"
)
MARINE_NAME_PATTERN <- paste0(
  "\\b(SOUND|BAY|HARBOR|HARBOUR|STRAIT|PASSAGE|INLET|OCEAN|ESTUARY|COVE|",
  "HOOD CANAL|NARROWS|LAGOON|BAHIA|ENSENADA|PACIFIC|GULF|COASTAL)\\b"
)

# ── Water Type suggestion ─────────────────────────────────────────────────────
# Each jurisdiction's attains.water_type_rules (config/jurisdictions.yml)
# turn a matched unit into Water Type choices. A rule applies when all of
# its conditions hold:
#   water         fresh | marine (from the unit's ATTAINS water types)
#   use_group     a designated use group (drinking_water, recreation, ...)
#   no_use_group  a use group that is not designated
#   use           regular expression matched against the use names
#   use_class     regular expression matched against the unit's use class
#   has_use_class true or false: whether the unit has a use class
#   unit_name     regular expression matched against the unit name
# and adds its `select` value. Every applying rule adds its value.

split_list <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(x)) character(0) else strsplit(x, "; ")[[1]]
}

# Rule fields are read with [[ ]]: `$` on a list matches partial names, so
# rule$use would return a rule's use_group.
rule_applies <- function(rule, w) {
  groups <- split_list(w[["use_groups"]])
  uses <- split_list(w[["uses"]])
  ok <- TRUE
  if (!is.null(rule[["water"]])) {
    ok <- ok && isTRUE(w[["water"]] == rule[["water"]])
  }
  if (!is.null(rule[["use_group"]])) {
    ok <- ok && rule[["use_group"]] %in% groups
  }
  if (!is.null(rule[["no_use_group"]])) {
    ok <- ok && !(rule[["no_use_group"]] %in% groups)
  }
  if (!is.null(rule[["use"]])) {
    ok <- ok && any(grepl(rule[["use"]], uses, ignore.case = TRUE, perl = TRUE))
  }
  if (!is.null(rule[["use_class"]])) {
    ok <- ok && any(grepl(rule[["use_class"]], split_list(w[["use_class"]]),
                          ignore.case = TRUE, perl = TRUE))
  }
  if (!is.null(rule[["has_use_class"]])) {
    ok <- ok && (length(split_list(w[["use_class"]])) > 0) ==
      isTRUE(rule[["has_use_class"]])
  }
  if (!is.null(rule[["unit_name"]])) {
    ok <- ok && isTRUE(grepl(rule[["unit_name"]], w[["assessmentunitname"]],
                             ignore.case = TRUE, perl = TRUE))
  }
  ok
}

# Water Type values for one matched outfall (character(0) when none apply).
suggest_water_types <- function(s, w) {
  rules <- s$attains$water_type_rules
  if (is.null(rules) || is.na(w$assessmentunitidentifier)) return(character(0))
  valid <- vapply(s$water_types, `[[`, "", "value")
  vals <- unlist(lapply(rules, function(r) if (rule_applies(r, w)) r[["select"]]))
  intersect(unique(vals), valid)
}

# Unit geometry for drawing on the map (simplified), by unit id.
attains_unit_shapes <- function(ids) {
  ids <- unique(ids[!is.na(ids)])
  if (!length(ids)) return(list())
  where <- sprintf(
    "assessmentunitidentifier IN (%s)",
    paste0("'", gsub("'", "''", ids), "'", collapse = ",")
  )
  out <- list()
  for (layer in names(ATTAINS_LAYERS)) {
    res <- gis_query(layer, list(
      where = where,
      outFields = "assessmentunitidentifier,assessmentunitname",
      returnGeometry = "true",
      outSR = 4326,
      maxAllowableOffset = 0.0001,
      geometryPrecision = 5
    ))
    for (f in res$features) {
      g <- f$geometry
      parts <- switch(
        layer,
        point = list(matrix(c(g$x, g$y), ncol = 2)),
        line = lapply(g$paths, ring_matrix),
        area = lapply(g$rings, ring_matrix)
      )
      out[[length(out) + 1]] <- list(
        id = f$attributes$assessmentunitidentifier,
        name = f$attributes$assessmentunitname,
        type = layer,
        parts = parts
      )
    }
  }
  # Washington units without geometry: grid cells, and the watershed of
  # HUC12-located units.
  got <- vapply(out, `[[`, "", "id")
  rest <- setdiff(ids, got)
  c(out, grid_unit_shapes(rest),
    tryCatch(huc_unit_shapes(rest), error = function(e) list()))
}

# ── Nearby waters (every unit in a map area) ─────────────────────────────────
# All assessment units in a lon/lat box (west, south, east, north), with
# geometry simplified to the box's scale, for the map's Nearby waters layer.
# grid_units: attains_units rows; Washington grid units without geometry of
# their own are added from their IDs. Returns list(shapes, info): shapes in
# attains_unit_shapes()'s form; info one row per unit (id, name, state and
# the map service's use groups) for unit_rule_rows().
attains_units_in_box <- function(box, grid_units = NULL) {
  tol <- (box[3] - box[1]) / 1500
  shapes <- list()
  info <- list()
  for (layer in names(ATTAINS_LAYERS)) {
    res <- gis_query(layer, list(
      geometry = sprintf("%.6f,%.6f,%.6f,%.6f", box[1], box[2], box[3], box[4]),
      geometryType = "esriGeometryEnvelope",
      inSR = 4326,
      spatialRel = "esriSpatialRelIntersects",
      outFields = paste(ATTAINS_GIS_FIELDS, collapse = ","),
      returnGeometry = "true",
      outSR = 4326,
      maxAllowableOffset = tol,
      geometryPrecision = 5
    ))
    if (!is.null(res$error)) {
      stop("ATTAINS geospatial query failed: ", res$error$message, call. = FALSE)
    }
    info[[layer]] <- gis_features_df(res, layer)
    for (f in res$features) {
      g <- f$geometry
      if (is.null(g)) next
      shapes[[length(shapes) + 1]] <- list(
        id = f$attributes$assessmentunitidentifier,
        name = f$attributes$assessmentunitname,
        type = layer,
        parts = switch(
          layer,
          point = list(matrix(c(g$x, g$y), ncol = 2)),
          line = lapply(g$paths, ring_matrix),
          area = lapply(g$rings, ring_matrix)
        )
      )
    }
  }
  info <- do.call(rbind, info)
  # Washington grid units with no geometry of their own, in the box.
  if (!is.null(grid_units) && nrow(grid_units)) {
    g <- grid_units[grepl(WA_GRID_ID, grid_units$assessmentunitidentifier), , drop = FALSE]
    g <- g[!g$assessmentunitidentifier %in% info$assessmentunitidentifier, , drop = FALSE]
    if (nrow(g)) {
      b <- wa_grid_cells(g$assessmentunitidentifier)
      inb <- !is.na(b[, 1]) & b[, 3] >= box[1] & b[, 1] <= box[3] &
        b[, 4] >= box[2] & b[, 2] <= box[4]
      if (any(inb)) {
        g <- g[inb, , drop = FALSE]
        shapes <- c(shapes, grid_unit_shapes(g$assessmentunitidentifier, g$assessmentunitname))
        info <- rbind(info, unit_candidate_rows(g, NA_real_))
      }
    }
  }
  if (!is.null(info)) info <- info[!duplicated(info$assessmentunitidentifier), , drop = FALSE]
  list(shapes = shapes, info = info)
}

# Rows the Water Type rules can read (water, uses, use_groups, use_class)
# for units from attains_units_in_box(): from `units` (the attains_units
# table) where the unit is in it, otherwise the map service's use groups and
# fresh or marine guessed from the name. No web requests.
unit_rule_rows <- function(info, units = NULL) {
  if (is.null(info) || !nrow(info)) return(NULL)
  groups <- vapply(seq_len(nrow(info)), function(i) {
    g <- names(ATTAINS_USE_GROUPS)[!is.na(unlist(info[i, ATTAINS_USE_GROUPS]))]
    if (length(g)) paste(g, collapse = "; ") else NA_character_
  }, "")
  out <- data.frame(
    assessmentunitidentifier = info$assessmentunitidentifier,
    assessmentunitname = info$assessmentunitname,
    state = info$state,
    use_groups = groups,
    water = NA_character_, uses = NA_character_, use_class = NA_character_,
    stringsAsFactors = FALSE
  )
  if (!is.null(units) && nrow(units)) {
    i <- match(out$assessmentunitidentifier, units$assessmentunitidentifier)
    hit <- !is.na(i)
    for (k in c("water", "uses", "use_class")) out[[k]][hit] <- units[[k]][i[hit]]
    ug <- hit & !is.na(units$use_groups[i])
    out$use_groups[ug] <- units$use_groups[i[ug]]
  }
  guess <- is.na(out$water)
  nm <- out$assessmentunitname[guess]
  out$water[guess] <- ifelse(
    grepl(MARINE_NAME_PATTERN, nm, ignore.case = TRUE) &
      !grepl(FRESH_NAME_PATTERN, nm, ignore.case = TRUE),
    "marine", "fresh"
  )
  out
}

# The Water Types a jurisdiction's ATTAINS rules can set, in its order (the
# map legend's entries).
rule_water_types <- function(s) {
  sel <- unique(unlist(lapply(s$attains$water_type_rules, `[[`, "select")))
  intersect(names(water_type_colors(s)), sel)
}

# ── App helpers ───────────────────────────────────────────────────────────────

# Columns that describe an outfall's match (everything but its location).
MATCH_COLS <- c(
  "assessmentunitidentifier", "assessmentunitname", "organizationid",
  "unit_state", "reportingcycle", "waterbodyreportlink", "geometry_type",
  "distance_m", "use_groups", "nearby", "match_method", "name_check",
  "water_types", "water", "use_class", "uses", "cycle", "water_source",
  "matched_on"
)

# A permit's outfalls with their locations and stored matches
# (outfall_waters, written by update_attains.R). Outfalls without a stored
# match have NA match columns; the app matches them when the permit is
# picked. NULL when the database has no permitted_features table.
load_permit_outfalls <- function(path, permit_id) {
  if (!file.exists(path)) return(NULL)
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  tabs <- DBI::dbListTables(con)
  if (!"permitted_features" %in% tabs) return(NULL)
  q <- function(sql) DBI::dbGetQuery(con, sql, params = list(permit_id))
  feat <- q("SELECT * FROM permitted_features WHERE permit_id = ?")
  if (!nrow(feat)) return(NULL)
  fac <- q("SELECT fac_lat, fac_long FROM facilities WHERE permit_id = ?")
  feat <- feat[!duplicated(feat$perm_feature_nmbr), , drop = FALSE]
  feat <- feat[order(feat$perm_feature_nmbr), , drop = FALSE]
  lat <- suppressWarnings(as.numeric(feat$feat_lat))
  lon <- suppressWarnings(as.numeric(feat$feat_long))
  own <- !is.na(lat) & !is.na(lon) & lat != 0 & lon != 0
  fac_lat <- suppressWarnings(as.numeric(fac$fac_lat[1]))
  fac_lon <- suppressWarnings(as.numeric(fac$fac_long[1]))
  pick <- function(x) if (is.null(x)) rep(NA_character_, nrow(feat)) else x
  out <- data.frame(
    perm_feature_nmbr = as.character(feat$perm_feature_nmbr),
    perm_feature_type_code = pick(feat$perm_feature_type_code),
    lat = ifelse(own, lat, fac_lat),
    lon = ifelse(own, lon, fac_lon),
    location_source = ifelse(own, "ICIS outfall", "ICIS facility"),
    icis_water_body = dplyr::coalesce(
      dplyr::na_if(pick(feat$state_water_body_name), ""),
      dplyr::na_if(pick(feat$water_body_name), "")
    ),
    moved = FALSE,
    stringsAsFactors = FALSE
  )
  ow <- if ("outfall_waters" %in% tabs) {
    q("SELECT * FROM outfall_waters WHERE permit_id = ?")
  }
  if (!is.null(ow) && nrow(ow)) {
    ow$perm_feature_nmbr <- as.character(ow$perm_feature_nmbr)
    ow <- ow[, intersect(c("perm_feature_nmbr", MATCH_COLS), names(ow)), drop = FALSE]
    out <- dplyr::left_join(out, ow, by = "perm_feature_nmbr")
  }
  for (k in setdiff(MATCH_COLS, names(out))) out[[k]] <- NA
  out$distance_m <- as.numeric(out$distance_m)
  out
}

# Match the outfalls in rows `i` (all by default) at their current
# locations. state: two-letter code of the permit.
rematch_outfalls <- function(outfalls, state, i = seq_len(nrow(outfalls)),
                             units = NULL) {
  i <- i[!is.na(outfalls$lat[i]) & !is.na(outfalls$lon[i])]
  if (!length(i)) return(outfalls)
  # Outfalls placed at the facility share a location: look each up once.
  key <- paste(outfalls$lat[i], outfalls$lon[i], outfalls$icis_water_body[i])
  uk <- unique(key)
  m <- do.call(rbind, lapply(i[match(uk, key)], function(k) {
    match_receiving_water(outfalls$lon[k], outfalls$lat[k], state,
                          outfalls$icis_water_body[k], units = units)
  }))
  m <- add_unit_details(m, units)[match(key, uk), , drop = FALSE]
  m$matched_on <- format(Sys.Date())
  for (k in MATCH_COLS) {
    outfalls[[k]][i] <- if (k %in% names(m)) m[[k]] else NA
  }
  outfalls
}

# Water Type values suggested by all of a permit's outfalls, in the order
# the jurisdiction lists its water types.
outfall_water_types <- function(s, outfalls) {
  if (is.null(outfalls) || !nrow(outfalls)) return(character(0))
  vals <- unlist(lapply(seq_len(nrow(outfalls)), function(i) {
    suggest_water_types(s, outfalls[i, , drop = FALSE])
  }))
  valid <- vapply(s$water_types, `[[`, "", "value")
  valid[valid %in% vals]
}

# Map colors for a jurisdiction's Water Types: each water type's `color` in
# config/jurisdictions.yml, else the next color of this colorblind-safe
# (Okabe-Ito) set in the order the water types are listed. A unit that sets
# no Water Type is gray.
WATER_TYPE_PALETTE <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7", "#56B4E9")
NO_WATER_TYPE_COLOR <- "#9E9E9E"
water_type_colors <- function(s) {
  wt <- s$water_types
  if (!length(wt)) return(character(0))
  stats::setNames(
    vapply(seq_along(wt), function(i) {
      wt[[i]][["color"]] %||% WATER_TYPE_PALETTE[(i - 1) %% length(WATER_TYPE_PALETTE) + 1]
    }, ""),
    vapply(wt, `[[`, "", "value")
  )
}
# The color of one matched unit (a row of outfalls): its first Water Type's.
unit_color <- function(s, w) {
  v <- suggest_water_types(s, w)
  cols <- water_type_colors(s)
  if (length(v) && v[1] %in% names(cols)) cols[[v[1]]] else NO_WATER_TYPE_COLOR
}
color_swatch <- function(col) {
  shiny::tags$span(
    class = "rw-swatch",
    style = sprintf("background:%s", col)
  )
}

water_type_labels <- function(s, values) {
  lab <- stats::setNames(
    vapply(s$water_types, `[[`, "", "label"),
    vapply(s$water_types, `[[`, "", "value")
  )
  unname(ifelse(values %in% names(lab), lab[values], values))
}

USE_GROUP_LABELS <- c(
  drinking_water = "drinking water", ecological = "aquatic life",
  fish_consumption = "fish consumption", recreation = "recreation",
  cultural = "cultural", other = "other"
)

# Table of a permit's receiving waters for the permit search page: one row
# per receiving water (assessment unit), listing the outfalls that
# discharge to it. Outfalls with no unit are grouped by the reason.
# restore: show a "restore ICIS location" link on outfalls with a saved edit
# (the app's restore_icis_one input).
receiving_waters_ui <- function(s, outfalls, restore = FALSE) {
  if (is.null(outfalls) || !nrow(outfalls)) {
    return(shiny::p(class = "text-muted",
                    "No outfalls for this permit in the ICIS data."))
  }
  muted <- function(...) shiny::tags$small(class = "text-muted", ...)
  warn <- function(...) {
    shiny::tags$small(class = "text-warning",
                      shiny::icon("triangle-exclamation"), " ", ...)
  }
  o <- outfalls
  o$label <- paste0(ifelse(o$perm_feature_type_code %in% "INO", "I", "E"),
                    o$perm_feature_nmbr)
  found <- !is.na(o$assessmentunitidentifier)
  o$group <- ifelse(
    found, o$assessmentunitidentifier,
    ifelse(is.na(o$lat), "No location in ICIS",
           ifelse(is.na(o$match_method), "Not matched yet",
                  ifelse(startsWith(o$match_method, "none "),
                         paste("No assessment unit", sub("^none ", "", o$match_method)),
                         o$match_method)))
  )
  labels <- function(x) paste(x, collapse = ", ")

  rows <- lapply(unique(o$group), function(g) {
    gr <- o[o$group == g, , drop = FALSE]
    u <- gr[1, , drop = FALSE]
    has_unit <- !is.na(u$assessmentunitidentifier)

    # Outfalls, with where their locations came from when that matters.
    at_fac <- gr$label[gr$location_source %in% "ICIS facility" & !gr$moved %in% TRUE]
    moved <- gr$label[gr$moved %in% TRUE]
    # Saved edits (R/location_edits.R): one line per outfall, with who and when.
    ed <- if ("edit_on" %in% names(gr)) which(!is.na(gr$edit_on) & !gr$moved %in% TRUE) else integer(0)
    outs <- shiny::tagList(
      shiny::tags$b(labels(gr$label)),
      if (length(at_fac)) {
        shiny::tagList(shiny::br(), muted(
          if (length(at_fac) == nrow(gr)) "At the facility location" else
            paste("At the facility location:", labels(at_fac)),
          " (ICIS has no outfall location)"
        ))
      },
      lapply(ed, function(k) {
        note <- gr$edit_note[k]
        shiny::tagList(shiny::br(), shiny::tags$small(
          class = "text-primary",
          sprintf("%s location edited by %s on %s%s", gr$label[k], gr$edit_by[k], gr$edit_on[k],
                  if (!is.na(note) && nzchar(note)) paste0(": ", note) else ""),
          if (restore) {
            shiny::tagList(" (", shiny::tags$a(
              href = "#", class = "rw-restore",
              onclick = sprintf(
                "Shiny.setInputValue('restore_icis_one', '%s', {priority: 'event'}); return false;",
                gsub("[^A-Za-z0-9_-]", "", gr$perm_feature_nmbr[k])
              ),
              "restore ICIS location", .noWS = "outside"
            ), ")")
          }
        ))
      }),
      if (length(moved)) {
        shiny::tagList(shiny::br(), shiny::tags$small(
          class = "text-primary", "Moved on the map (not saved): ", labels(moved)
        ))
      }
    )

    if (!has_unit) {
      return(shiny::tags$tr(
        shiny::tags$td(muted(
          g, if (grepl("^No assessment unit", g)) ". Drag the markers to the discharge point."
        )),
        shiny::tags$td(outs), shiny::tags$td(), shiny::tags$td(),
        shiny::tags$td(muted("none")),
        shiny::tags$td(muted(labels(unique(stats::na.omit(gr$icis_water_body)))))
      ))
    }

    d <- if (all(is.na(gr$distance_m))) c(0, 0) else range(gr$distance_m, na.rm = TRUE)
    dist <- if (d[1] == d[2]) {
      sprintf("%s m away", format(d[1], big.mark = ","))
    } else {
      sprintf("%s to %s m away", format(d[1], big.mark = ","), format(d[2], big.mark = ","))
    }
    unit <- shiny::tagList(
      if (!is.na(u$waterbodyreportlink)) {
        shiny::tags$a(href = u$waterbodyreportlink, target = "_blank",
                      u$assessmentunitname)
      } else {
        u$assessmentunitname
      },
      shiny::br(), muted(u$assessmentunitidentifier), shiny::br(),
      if (d[2] > 500) warn(dist, ". Check the outfall locations.") else muted(dist)
    )

    water <- if (!is.na(u$water)) {
      shiny::tagList(
        if (u$water == "marine") "Marine or estuarine" else "Fresh",
        shiny::br(),
        if (identical(u$water_source, "guessed from the unit name")) {
          muted("guessed from the name")
        } else if (!is.na(u$water_types)) {
          muted(tolower(gsub("; ", ", ", u$water_types)))
        }
      )
    }

    uses <- split_list(u$uses)
    cls <- split_list(u$use_class)
    use_cell <- shiny::tagList(
      if (length(cls)) shiny::tags$b("Use class ", paste(cls, collapse = ", ")),
      if (length(uses)) {
        shiny::tags$ul(class = "rw-uses", lapply(uses, shiny::tags$li))
      } else if (!is.na(u$use_groups) && nzchar(u$use_groups)) {
        shiny::tagList(
          if (length(cls)) shiny::br(),
          paste(USE_GROUP_LABELS[split_list(u$use_groups)], collapse = ", "),
          shiny::br(), muted("use groups only")
        )
      }
    )

    sets_v <- suggest_water_types(s, u)
    sets <- water_type_labels(s, sets_v)
    set_cols <- water_type_colors(s)

    # ICIS names: one line per distinct name, with its outfalls when the
    # outfalls disagree.
    nm <- dplyr::coalesce(gr$icis_water_body, "")
    icis_names <- unique(nm)
    icis <- shiny::tagList(lapply(seq_along(icis_names), function(j) {
      n <- icis_names[j]
      shiny::tagList(
        if (j > 1) shiny::br(),
        if (nzchar(n)) n else muted("not recorded"),
        if (length(icis_names) > 1) muted(" (", labels(gr$label[nm == n]), ")")
      )
    }))
    if (any(gr$name_check %in% c(0, FALSE, "0", "FALSE"))) {
      icis <- shiny::tagList(icis, shiny::br(),
                             warn("Different name. Check the outfall locations."))
    }

    shiny::tags$tr(
      shiny::tags$td(unit), shiny::tags$td(outs), shiny::tags$td(water),
      shiny::tags$td(use_cell),
      shiny::tags$td(if (length(sets)) {
        # The swatch is the unit's color on the map.
        lapply(seq_along(sets), function(j) shiny::tagList(
          if (j > 1) shiny::br(),
          color_swatch(set_cols[[sets_v[j]]] %||% NO_WATER_TYPE_COLOR), sets[j]
        ))
      } else {
        shiny::tagList(color_swatch(NO_WATER_TYPE_COLOR), muted("none"))
      }),
      shiny::tags$td(icis)
    )
  })
  shiny::tags$table(
    class = "table table-sm receiving-waters",
    shiny::tags$thead(shiny::tags$tr(lapply(
      c("Receiving water (ATTAINS)", "Outfalls", "Water", "Designated uses",
        "Sets Water Type", "ICIS receiving water"),
      shiny::tags$th
    ))),
    shiny::tags$tbody(rows)
  )
}
