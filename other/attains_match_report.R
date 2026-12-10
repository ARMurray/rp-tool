# How well update_attains.R matched outfalls to ATTAINS assessment units.
#
#   Rscript other/attains_match_report.R
#
# Reads the SQLite file (PR_RP_SQLITE, default data/pr_rp.sqlite) without
# changing it. Prints counts by state and samples of unmatched outfalls and
# of matches whose name differs from ICIS's receiving water, and writes
# every one of those outfalls to data/attains_match_review.csv.

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
})

sqlite <- Sys.getenv("PR_RP_SQLITE", unset = "data/pr_rp.sqlite")
con <- dbConnect(RSQLite::SQLite(), sqlite, flags = RSQLite::SQLITE_RO)
ow <- dbGetQuery(con, "SELECT * FROM outfall_waters")
dbDisconnect(con)

ow <- ow %>%
  mutate(
    state = substr(permit_id, 1, 2),
    found = !is.na(assessmentunitidentifier),
    lat = as.numeric(lat),
    lon = as.numeric(lon),
    watershed = grepl("^HUC\\s*\\d*\\s*NAME\\s*:", assessmentunitname, ignore.case = TRUE) |
      grepl("_WS_", assessmentunitidentifier, fixed = TRUE),
    name_differs = found & name_check %in% c(0, "0", FALSE, "FALSE"),
    # Locations that cannot be right for a Region 10 or Caribbean permit.
    bad_location = is.na(lat) | is.na(lon) | lat == 0 | lon == 0 | lon > 0,
    no_icis_name = is.na(icis_water_body) | !nzchar(icis_water_body),
    status = case_when(
      found ~ "matched",
      bad_location ~ "missing or impossible location",
      TRUE ~ coalesce(match_method, "not matched")
    )
  )

line <- function(...) cat(sprintf(...), "\n", sep = "")
pct <- function(x, n) sprintf("%d (%.0f%%)", x, 100 * x / max(n, 1))

cat("\n== By state ==\n")
by_state <- ow %>%
  group_by(state) %>%
  summarise(
    outfalls = n(),
    matched = sum(found),
    by_icis_name = sum(match_method %in% "location and ICIS name"),
    watershed_unit = sum(watershed),
    name_differs = sum(name_differs),
    no_icis_name = sum(no_icis_name),
    at_facility = sum(location_source %in% "ICIS facility"),
    unmatched = sum(!found),
    bad_location = sum(!found & bad_location),
    .groups = "drop"
  )
print(as.data.frame(by_state), row.names = FALSE)

cat("\n== Unmatched outfalls by reason and location source ==\n")
print(as.data.frame(count(filter(ow, !found), state, status, location_source)),
      row.names = FALSE)

cat("\n== Distance to the matched unit (m) ==\n")
print(as.data.frame(
  ow %>%
    filter(found) %>%
    mutate(distance = cut(as.numeric(distance_m), c(-1, 0, 25, 100, 250, 500, 1000, 5000),
                          labels = c("inside", "1-25", "26-100", "101-250",
                                     "251-500", "501-1000", "1001-5000"))) %>%
    count(state, distance) %>%
    tidyr::pivot_wider(names_from = distance, values_from = n, values_fill = 0)
), row.names = FALSE)

cat("\n== Sample of matches whose name differs from ICIS ==\n")
set.seed(1)
print(
  ow %>%
    filter(name_differs) %>%
    slice_sample(n = 25) %>%
    transmute(permit_id, outfall = perm_feature_nmbr, location_source,
              icis = substr(icis_water_body, 1, 35),
              attains = substr(assessmentunitname, 1, 40),
              type = geometry_type, m = distance_m) %>%
    arrange(permit_id) %>%
    as.data.frame(),
  row.names = FALSE
)

cat("\n== Sample of unmatched outfalls ==\n")
print(
  ow %>%
    filter(!found) %>%
    slice_sample(n = 25) %>%
    transmute(permit_id, outfall = perm_feature_nmbr, location_source, lat, lon,
              icis = substr(icis_water_body, 1, 35), status) %>%
    arrange(permit_id) %>%
    as.data.frame(),
  row.names = FALSE
)

review <- ow %>%
  filter(!found | name_differs) %>%
  select(state, permit_id, perm_feature_nmbr, perm_feature_type_code,
         location_source, lat, lon, icis_water_body, status,
         assessmentunitidentifier, assessmentunitname, geometry_type,
         distance_m, nearby, match_method, name_differs, watershed) %>%
  arrange(state, permit_id, perm_feature_nmbr)
out <- file.path(dirname(sqlite), "attains_match_review.csv")
write.csv(review, out, row.names = FALSE, na = "")
line("\n%s outfalls to review written to %s", nrow(review), out)
line("Total: %d outfalls, %s matched, %s unmatched, %s name differs",
     nrow(ow), pct(sum(ow$found), nrow(ow)), pct(sum(!ow$found), nrow(ow)),
     pct(sum(ow$name_differs), sum(ow$found)))
