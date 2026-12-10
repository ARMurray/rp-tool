# =============================================================================
# region10_dmr_gaps.R
#
# Pulls DMR data for Region 10 permits (AK, ID, OR, WA) from ICIS-NPDES and
# lists the parameters facilities report that have no criterion in the
# state's crosswalk (data/crosswalks/<ST>.csv). The goal is to find the
# largest gaps: parameters many permits report that the RP calculator cannot
# evaluate yet.
#
# Usage (from the repository root):
#   Rscript other/region10_dmr_gaps.R               # pull from ICIS, then tabulate
#   Rscript other/region10_dmr_gaps.R --from-cache  # tabulate the last pull again
#
# The Oracle connection uses the same environment variables as refresh_db.R
# (ICIS_USER, ICIS_PW, ICIS_DSN, ICIS_DRIVER, TNS_ADMIN, INSTANT_CLIENT).
# Optional settings:
#   R10_STATES        states to pull               default "AK,ID,OR,WA"
#   R10_PERMIT_TYPES  ICIS permit type codes       default "NPD" (individual
#                     permits). Use "NPD,GPC" to add general permit covers.
#   DMR_YEARS_BACK    years of DMR data            default 5
#   R10_GAPS_DIR      output folder                default data/region10_gaps
#
# Outputs (in R10_GAPS_DIR; data/ is not committed):
#   r10_dmr_aggregate.csv   the pull, aggregated in Oracle to one row per
#                           permit x outfall x parameter x unit x statistic.
#                           --from-cache reads this file.
#   coverage_by_state.csv   per state: permits, parameters reported, and the
#                           share of parameters and reported values that link
#                           to a criterion
#   parameters_by_state.csv every reported parameter per state, linked or not,
#                           with usage counts and, for gaps, the reason
#   gaps_by_state.csv       unlinked parameters only, ranked by permits
#                           reporting them
#   gaps_region.csv         unlinked parameters summed across the states,
#                           ranked
#   region10_dmr_gaps.xlsx  the four tables above as sheets (needs writexl)
#
# How a reported parameter is classified
#   Linked          the parameter code has at least one numeric criterion in
#                   the state's crosswalk. Ammonia codes 82230 and 00609 count
#                   as 00610, as in the app.
#   Gap reasons, for codes that are not linked:
#     "Criterion left out of crosswalk"   EPA's criteria database has a
#         criterion for this code in this state, but the build left it out
#         (equation, see-notes value, or a unit DMR values can't be compared
#         with). Fixable by adding the criterion or its equation.
#     "Possible criterion with no ICIS code"   the state has a criterion
#         whose pollutant name matches this parameter's description but which
#         has no ICIS code in the national crosswalk (ammonia is the common
#         case). Fixable by matching the name to the code.
#     "No criterion in EPA database"   nothing for this code in the state's
#         criteria. Usually a technology or process parameter (BOD, TSS,
#         flow, oil and grease) rather than a water quality gap.
#   measure: whether the reported values are concentrations or similar
#   measured values, or only loads, flows or percentages. A parameter
#   reported only as a load or flow can't be compared with a criterion even
#   if one is added.
# =============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
})

`%||%` <- function(a, b) if (is.null(a)) b else a

args <- commandArgs(trailingOnly = TRUE)
FROM_CACHE <- "--from-cache" %in% args
# FROM_CACHE <- TRUE
split_env <- function(name, default) {
  x <- trimws(strsplit(Sys.getenv(name, unset = default), ",")[[1]])
  x[nzchar(x)]
}
STATES <- toupper(split_env("R10_STATES", "AK,ID,OR,WA"))
PERMIT_TYPES <- toupper(split_env("R10_PERMIT_TYPES", "NPD"))
DMR_YEARS_BACK <- as.numeric(Sys.getenv("DMR_YEARS_BACK", unset = "5"))
OUT_DIR <- Sys.getenv("R10_GAPS_DIR", unset = "data/region10_gaps")
CACHE_PATH <- file.path(OUT_DIR, "r10_dmr_aggregate.csv")

CROSSWALK_DIR <- "data/crosswalks"
NATIONAL_PATH <- "other/national_crosswalk/national_crosswalk.csv"
PR_CROSSWALK_PATH <- "data/crosswalk_v2.csv"

# Same as AMMONIA_ALIAS_CODES in app.R: reported under these codes, matched
# to criteria under 00610.
AMMONIA_ALIAS_CODES <- c("82230", "00609")

log_msg <- function(...) {
  cat(format(Sys.time(), "[%H:%M:%S]"), ..., "\n")
  flush.console()
}

if (!file.exists(NATIONAL_PATH) || !dir.exists(CROSSWALK_DIR)) {
  stop("Run this from the repository root (needs ", NATIONAL_PATH, " and ",
       CROSSWALK_DIR, "/).", call. = FALSE)
}
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# ── 1. Pull from ICIS-NPDES, aggregated in Oracle ────────────────────────────

pull_dmr_aggregate <- function() {
  if (!requireNamespace("odbc", quietly = TRUE)) {
    stop("The odbc package is needed to pull from ICIS. install.packages('odbc')",
         call. = FALSE)
  }
  user <- Sys.getenv("ICIS_USER")
  pw <- Sys.getenv("ICIS_PW")
  if (!nzchar(user) || !nzchar(pw)) {
    stop("Set ICIS_USER and ICIS_PW (as for refresh_db.R), or use --from-cache.",
         call. = FALSE)
  }
  tns <- Sys.getenv("TNS_ADMIN", unset = "C:/ODBC/instantclient_23_0/network/admin")
  ic <- Sys.getenv("INSTANT_CLIENT", unset = "C:\\ODBC\\instantclient_23_0")
  Sys.setenv(TNS_ADMIN = tns)
  Sys.setenv(PATH = paste(ic, Sys.getenv("PATH"), sep = ";"))

  log_msg("Connecting to ICIS-NPDES Oracle...")
  ora <- dbConnect(
    odbc::odbc(),
    .connection_string = sprintf(
      "Driver=%s;Dbq=%s;Uid=%s;Pwd=%s;",
      Sys.getenv("ICIS_DRIVER", unset = "{Oracle in instantclient_23_0}"),
      Sys.getenv("ICIS_DSN", unset = "ICISCOPY_SID"),
      user, pw
    )
  )
  on.exit(dbDisconnect(ora), add = TRUE)

  in_list <- function(x) paste0("('", paste(x, collapse = "','"), "')")
  cutoff <- format(seq(Sys.Date(), by = paste0("-", DMR_YEARS_BACK, " years"),
                       length.out = 2)[2], "%Y-%m-%d")

  # Same join chain and permit filters as refresh_db.R's DMR query, grouped
  # so only summary rows come back. limited = the value had a numeric permit
  # limit (monitor-only "report" requirements have none).
  sql <- sprintf("
SELECT
  p.external_permit_nmbr                        AS permit_id,
  p.permit_type_code,
  p.major_minor_status_flag,
  pf.perm_feature_nmbr,
  fp.parameter_code,
  rp.parameter_desc,
  ru.unit_desc                                  AS dmr_unit_desc,
  rsbt.statistical_base_type_code,
  CASE WHEN lv.limit_value_nmbr IS NULL THEN 0 ELSE 1 END AS limited,
  COUNT(v.dmr_value_nmbr)                       AS n_values,
  SUM(CASE WHEN v.nodi_code IS NOT NULL THEN 1 ELSE 0 END) AS n_nodi,
  MEDIAN(v.dmr_value_nmbr)                      AS median_value,
  MAX(v.dmr_value_nmbr)                         AS max_value,
  MIN(ev.monitoring_period_end_date)            AS first_period,
  MAX(ev.monitoring_period_end_date)            AS last_period
FROM icis_permit p
JOIN icis_perm_feature pf
  ON p.activity_id = pf.activity_id
  AND pf.perm_feature_type_code IN ('EXO', 'INO')
JOIN icis_limit_set ls
  ON pf.perm_feature_id = ls.perm_feature_id
JOIN icis_dmr_event ev
  ON ls.limit_set_id = ev.limit_set_id
  AND ev.monitoring_period_end_date >= TO_DATE('%s', 'YYYY-MM-DD')
JOIN icis_dmr_form df
  ON ev.dmr_event_id = df.dmr_event_id
JOIN icis_dmr_form_parameter fp
  ON df.dmr_form_id = fp.dmr_form_id
JOIN icis_dmr_parameter dp
  ON fp.dmr_form_parameter_id = dp.dmr_form_parameter_id
JOIN icis_dmr_value v
  ON dp.dmr_parameter_id = v.dmr_parameter_id
LEFT JOIN icis_dmr_form_value fv
  ON v.dmr_form_value_id = fv.dmr_form_value_id
LEFT JOIN icis_limit_value lv
  ON fv.limit_value_id = lv.limit_value_id
LEFT JOIN ref_statistical_base rsb
  ON lv.statistical_base_code = rsb.statistical_base_code
LEFT JOIN ref_statistical_base_type rsbt
  ON rsb.statistical_base_type_code = rsbt.statistical_base_type_code
JOIN ref_parameter rp
  ON fp.parameter_code = rp.parameter_code
LEFT JOIN ref_unit ru
  ON v.unit_code = ru.unit_code
WHERE SUBSTR(p.external_permit_nmbr, 1, 2) IN %s
AND p.version_nmbr = 0
AND p.permit_status_code IN ('EFF', 'ADC', 'PND')
AND p.permit_type_code IN %s
AND pf.perm_feature_nmbr IS NOT NULL
GROUP BY
  p.external_permit_nmbr, p.permit_type_code, p.major_minor_status_flag,
  pf.perm_feature_nmbr, fp.parameter_code, rp.parameter_desc, ru.unit_desc,
  rsbt.statistical_base_type_code,
  CASE WHEN lv.limit_value_nmbr IS NULL THEN 0 ELSE 1 END
", cutoff, in_list(STATES), in_list(PERMIT_TYPES))

  log_msg(sprintf("Querying DMR data for %s (%s permits, since %s)...",
                  paste(STATES, collapse = ", "),
                  paste(PERMIT_TYPES, collapse = "/"), cutoff))
  t0 <- proc.time()[["elapsed"]]
  df <- dbGetQuery(ora, sql)
  log_msg(sprintf("  -> %d rows in %.0fs", nrow(df),
                  proc.time()[["elapsed"]] - t0))
  names(df) <- tolower(names(df))
  df %>%
    mutate(
      across(c(first_period, last_period), ~ format(as.Date(.x), "%Y-%m-%d")),
      across(c(n_values, n_nodi, limited), as.integer),
      across(c(median_value, max_value), as.numeric)
    )
}

if (FROM_CACHE) {
  if (!file.exists(CACHE_PATH)) {
    stop("No cached pull at ", CACHE_PATH, ". Run without --from-cache first.",
         call. = FALSE)
  }
  log_msg("Reading cached pull:", CACHE_PATH)
} else {
  write_csv(pull_dmr_aggregate(), CACHE_PATH, na = "")
  log_msg("Saved pull:", CACHE_PATH)
}

agg <- read_csv(
  CACHE_PATH,
  col_types = cols(
    permit_id = "c", perm_feature_nmbr = "c", parameter_code = "c",
    statistical_base_type_code = "c", major_minor_status_flag = "c",
    .default = col_guess()
  ),
  show_col_types = FALSE
) %>%
  mutate(
    state = substr(permit_id, 1, 2),
    parameter_code = str_pad(parameter_code, 5, "left", "0"),
    match_code = if_else(parameter_code %in% AMMONIA_ALIAS_CODES, "00610",
                         parameter_code)
  ) %>%
  filter(state %in% STATES)

if (nrow(agg) == 0) stop("The pull has no rows for ", paste(STATES, collapse = ", "))

# ── 2. What each value measures, from its unit ───────────────────────────────
# ICIS returns long unit names ("Pounds per Day"); a cache made elsewhere may
# hold short ones ("lbs/d"). Both are handled.

measure_of_unit <- function(u) {
  x <- tolower(coalesce(u, ""))
  case_when(
    x == "" ~ "No unit",
    str_detect(x, "percent|^%$") ~ "Percent",
    str_detect(x, "gallons|cubic feet|cubic meters|^mgd$|^gpd$|^cfs$|gal/|liters per (day|second|minute)") ~ "Flow",
    str_detect(x, "per day|per year|per month|/d$|/day$|/yr$|^lbs?$|^kg$|^pounds$|^kilograms$|^tons") ~ "Load",
    TRUE ~ "Concentration or measured value"
  )
}

agg <- agg %>% mutate(measure = measure_of_unit(dmr_unit_desc))

# ── 3. Criteria: state crosswalks and EPA's national database ────────────────

read_crosswalk_codes <- function(path) {
  read_csv(path, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
    filter(!is.na(parameter_code), parameter_code != "NA",
           !is.na(suppressWarnings(as.numeric(CRITERION_VALUE)))) %>%
    transmute(parameter_code = str_pad(parameter_code, 5, "left", "0"),
              UNIT_NAME) %>%
    distinct()
}

crosswalks <- lapply(stats::setNames(nm = STATES), function(st) {
  p <- file.path(CROSSWALK_DIR, paste0(st, ".csv"))
  if (!file.exists(p)) {
    warning("No crosswalk for ", st, " at ", p, "; every parameter will show as a gap.",
            call. = FALSE)
    return(tibble(parameter_code = character(), UNIT_NAME = character()))
  }
  read_crosswalk_codes(p)
})
linked_codes <- bind_rows(crosswalks, .id = "state") %>%
  group_by(state, match_code = parameter_code) %>%
  summarise(crosswalk_unit = paste(sort(unique(UNIT_NAME)), collapse = "; "),
            .groups = "drop")

pr_codes <- if (file.exists(PR_CROSSWALK_PATH)) {
  read_crosswalk_codes(PR_CROSSWALK_PATH)$parameter_code
} else character()

national <- read_csv(NATIONAL_PATH, col_types = cols(.default = "c"),
                     show_col_types = FALSE) %>%
  filter(ENTITY_ABBR %in% STATES)

# Coded criteria the crosswalk build left out, with why.
left_out <- national %>%
  filter(!is.na(parameter_code)) %>%
  mutate(
    match_code = str_pad(parameter_code, 5, "left", "0"),
    value = str_squish(CRITERION_VALUE),
    why = case_when(
      str_detect(value, regex("^see\\s+(equation|notes|table)", TRUE)) ~ "equation or see-notes value",
      is.na(suppressWarnings(as.numeric(value))) ~ "value not a number",
      TRUE ~ paste0("unit not comparable (", UNIT_NAME, ")")
    )
  ) %>%
  anti_join(linked_codes, by = c(ENTITY_ABBR = "state", "match_code")) %>%
  group_by(state = ENTITY_ABBR, match_code) %>%
  summarise(
    n_left_out = n_distinct(CRITERION_ID),
    left_out_why = paste(sort(unique(why)), collapse = "; "),
    left_out_examples = paste(head(unique(paste0(POLLUTANT_NAME, ": ", value)), 3),
                              collapse = " | "),
    .groups = "drop"
  )

# Criteria with no ICIS code, matched to DMR parameter descriptions by name:
# every distinctive word of the pollutant name must appear in the
# description ("ammonia" -> "Nitrogen, ammonia total (as N)").
STOP_WORDS <- c("dissolved", "recoverable", "above", "ambient", "rise",
                "increase", "variation", "and", "derivatives", "metabolites",
                "other", "with", "from", "water")
STOP_WORDS <- c(STOP_WORDS, "the", "for", "all", "non")
# "total" must match too, but can't be a name's only word.
WEAK_WORDS <- c("total")
name_words <- function(x) {
  w <- str_split(str_to_lower(x), "[^a-z]+")[[1]]
  w <- unique(w[nchar(w) >= 3 & !w %in% STOP_WORDS])
  if (all(w %in% WEAK_WORDS)) character() else w
}
uncoded <- national %>%
  filter(is.na(parameter_code)) %>%
  distinct(state = ENTITY_ABBR, POLLUTANT_NAME)
uncoded$words <- lapply(uncoded$POLLUTANT_NAME, name_words)
uncoded <- uncoded[lengths(uncoded$words) > 0, ]

uncoded_matches <- function(st, desc) {
  u <- uncoded[uncoded$state == st, ]
  if (!nrow(u) || is.na(desc)) return(NA_character_)
  dw <- name_words(desc)
  hit <- vapply(u$words, function(w) all(w %in% dw), logical(1))
  if (!any(hit)) NA_character_ else paste(sort(unique(u$POLLUTANT_NAME[hit])), collapse = "; ")
}

# ── 4. Per state x parameter ─────────────────────────────────────────────────

top_values <- function(x, w, n = 3) {
  s <- tapply(w, x, sum)
  s <- sort(s[!is.na(names(s))], decreasing = TRUE)
  paste(head(names(s), n), collapse = "; ")
}

permits_by_state <- agg %>%
  group_by(state) %>%
  summarise(permits_in_state = n_distinct(permit_id), .groups = "drop")

by_param <- agg %>%
  # Copies, so the summary columns below don't mask the inputs.
  mutate(nv = n_values, med = median_value, mx = max_value) %>%
  group_by(state, parameter_code) %>%
  summarise(
    match_code = first(match_code),
    parameter_desc = names(sort(table(parameter_desc), decreasing = TRUE))[1],
    n_permits = n_distinct(permit_id),
    n_major_permits = n_distinct(permit_id[major_minor_status_flag %in% "M"]),
    n_permits_limited = n_distinct(permit_id[limited == 1]),
    n_outfalls = n_distinct(paste(permit_id, perm_feature_nmbr)),
    n_values = sum(nv, na.rm = TRUE),
    n_nodi = sum(n_nodi, na.rm = TRUE),
    n_conc_values = sum(nv[measure == "Concentration or measured value"], na.rm = TRUE),
    measures = top_values(measure, nv),
    units = top_values(dmr_unit_desc, nv),
    statistics = top_values(statistical_base_type_code, nv),
    # Median of the per-outfall medians, in the most-reported concentration unit.
    main_conc_unit = {
      cu <- dmr_unit_desc[measure == "Concentration or measured value"]
      cw <- nv[measure == "Concentration or measured value"]
      if (length(cu)) top_values(cu, cw, 1) else NA_character_
    },
    typical_value = {
      keep <- measure == "Concentration or measured value" & dmr_unit_desc %in% main_conc_unit
      if (any(keep)) stats::median(med[keep], na.rm = TRUE) else NA_real_
    },
    max_value = {
      keep <- measure == "Concentration or measured value" & dmr_unit_desc %in% main_conc_unit
      if (any(keep)) suppressWarnings(max(mx[keep], na.rm = TRUE)) else NA_real_
    },
    first_period = min(first_period, na.rm = TRUE),
    last_period = max(last_period, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(max_value = if_else(is.finite(max_value), max_value, NA_real_)) %>%
  left_join(permits_by_state, by = "state") %>%
  left_join(linked_codes, by = c("state", "match_code")) %>%
  left_join(left_out, by = c("state", "match_code")) %>%
  mutate(
    linked = !is.na(crosswalk_unit),
    measure = if_else(n_conc_values > 0, "Concentration or measured value",
                      "Load, flow or percent only"),
    pct_permits_in_state = round(100 * n_permits / permits_in_state, 1)
  )

by_param$uncoded_criteria <- mapply(
  function(st, d, l) if (l) NA_character_ else uncoded_matches(st, d),
  by_param$state, by_param$parameter_desc, by_param$linked
)

other_states <- linked_codes %>%
  group_by(match_code) %>%
  summarise(linked_states = list(state), .groups = "drop")

by_param <- by_param %>%
  left_join(other_states, by = "match_code") %>%
  mutate(
    status = case_when(
      linked ~ "Linked",
      !is.na(n_left_out) ~ "Criterion left out of crosswalk",
      !is.na(uncoded_criteria) ~ "Possible criterion with no ICIS code",
      TRUE ~ "No criterion in EPA database"
    ),
    criterion_in_other_r10_states = vapply(
      seq_along(state),
      function(i) paste(setdiff(linked_states[[i]] %||% character(), state[i]), collapse = ", "),
      character(1)
    ),
    criterion_in_pr = match_code %in% pr_codes
  ) %>%
  select(
    state, parameter_code, parameter_desc, status, measure,
    n_permits, pct_permits_in_state, n_major_permits, n_permits_limited,
    n_outfalls, n_values, n_nodi, n_conc_values,
    units, main_conc_unit, typical_value, max_value, statistics,
    first_period, last_period, crosswalk_unit,
    left_out_why, left_out_examples, uncoded_criteria,
    criterion_in_other_r10_states, criterion_in_pr
  ) %>%
  arrange(state, desc(n_permits), desc(n_values))

gaps_by_state <- by_param %>%
  filter(status != "Linked") %>%
  select(-crosswalk_unit) %>%
  arrange(state, desc(measure == "Concentration or measured value"),
          desc(n_permits), desc(n_values))

gaps_region <- gaps_by_state %>%
  group_by(parameter_code) %>%
  summarise(
    parameter_desc = first(parameter_desc),
    states_reporting = paste(sort(unique(state)), collapse = ", "),
    status_by_state = paste(paste0(state, ": ", status), collapse = "; "),
    measure = if_else(any(measure == "Concentration or measured value"),
                      "Concentration or measured value", "Load, flow or percent only"),
    n_permits = sum(n_permits),
    n_major_permits = sum(n_major_permits),
    n_permits_limited = sum(n_permits_limited),
    n_outfalls = sum(n_outfalls),
    n_values = sum(n_values),
    n_conc_values = sum(n_conc_values),
    main_conc_unit = first(na.omit(main_conc_unit)),
    criterion_in_other_r10_states = paste(sort(unique(unlist(
      strsplit(criterion_in_other_r10_states[nzchar(criterion_in_other_r10_states)], ", ")
    ))), collapse = ", "),
    criterion_in_pr = any(criterion_in_pr),
    .groups = "drop"
  ) %>%
  arrange(desc(measure == "Concentration or measured value"),
          desc(n_permits), desc(n_values))

coverage_by_state <- by_param %>%
  group_by(state) %>%
  summarise(
    parameters_reported = n(),
    parameters_linked = sum(status == "Linked"),
    parameters_gap_concentration = sum(status != "Linked" &
                                         measure == "Concentration or measured value"),
    gap_left_out = sum(status == "Criterion left out of crosswalk"),
    gap_uncoded = sum(status == "Possible criterion with no ICIS code"),
    gap_no_criterion = sum(status == "No criterion in EPA database"),
    conc_values = sum(n_conc_values),
    conc_values_linked = sum(n_conc_values[status == "Linked"]),
    .groups = "drop"
  ) %>%
  left_join(permits_by_state, by = "state") %>%
  mutate(
    permits = permits_in_state,
    pct_parameters_linked = round(100 * parameters_linked / parameters_reported, 1),
    pct_conc_values_linked = round(100 * conc_values_linked / pmax(conc_values, 1), 1)
  ) %>%
  select(state, permits, parameters_reported, parameters_linked,
         pct_parameters_linked, parameters_gap_concentration, gap_left_out,
         gap_uncoded, gap_no_criterion, conc_values, conc_values_linked,
         pct_conc_values_linked)

# ── 5. Write and print ───────────────────────────────────────────────────────

outputs <- list(
  coverage_by_state = coverage_by_state,
  gaps_region = gaps_region,
  gaps_by_state = gaps_by_state,
  parameters_by_state = by_param
)
for (nm in names(outputs)) {
  write_csv(outputs[[nm]], file.path(OUT_DIR, paste0(nm, ".csv")), na = "")
}
if (requireNamespace("writexl", quietly = TRUE)) {
  writexl::write_xlsx(outputs, file.path(OUT_DIR, "region10_dmr_gaps.xlsx"))
}
log_msg("Wrote tables to", OUT_DIR)

options(width = 200)
cat("\nCoverage by state\n")
print(as.data.frame(coverage_by_state %>%
  select(state, permits, parameters_reported, pct_parameters_linked,
         pct_conc_values_linked, gap_left_out, gap_uncoded, gap_no_criterion)),
  row.names = FALSE)

cat("\nLargest gaps: concentration parameters with no linked criterion, by permits reporting\n")
print(as.data.frame(gaps_region %>%
  filter(measure == "Concentration or measured value") %>%
  transmute(code = parameter_code, parameter = str_trunc(parameter_desc, 40),
            permits = n_permits, majors = n_major_permits,
            limited = n_permits_limited, states = states_reporting,
            status = str_trunc(status_by_state, 60)) %>%
  head(30)), row.names = FALSE)
