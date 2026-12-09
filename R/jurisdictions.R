# Jurisdiction settings and the landing-page map.
#
# config/jurisdictions.yml holds per-jurisdiction settings layered as
#   national defaults -> EPA region -> jurisdiction.
# jurisdiction_settings() merges the layers for one jurisdiction and records
# which layer each value came from, so the info modal can show it.

# ── Loading and merging ───────────────────────────────────────────────────────

load_jurisdiction_config <- function(path = "config/jurisdictions.yml") {
  cfg <- yaml::read_yaml(path)
  cfg$defaults <- cfg$defaults %||% list()
  cfg$regions <- cfg$regions %||% list()
  cfg$jurisdictions <- cfg$jurisdictions %||% list()
  validate_jurisdiction_config(cfg)
  cfg
}

enabled_jurisdictions <- function(cfg) {
  ids <- names(cfg$jurisdictions)
  ids[vapply(cfg$jurisdictions, function(j) isTRUE(j$enabled), logical(1))]
}

REQUIRED_SETTINGS <- c(
  "rp.dilution_ratio", "rp.confidence_level", "rp.target_percentile",
  "receiving_water.hardness_mg_l", "receiving_water.ph_su",
  "receiving_water.temperature_c"
)

# Fail at startup with a readable message rather than mid-session.
validate_jurisdiction_config <- function(cfg) {
  problems <- character(0)
  for (id in enabled_jurisdictions(cfg)) {
    j <- cfg$jurisdictions[[id]]
    need <- c("name", "type", "region", "permit_prefixes", "crosswalk", "wqs",
              "water_types", "default_water_type")
    miss <- setdiff(need, names(j))
    if (length(miss)) {
      problems <- c(problems, sprintf("%s: missing %s", id, paste(miss, collapse = ", ")))
      next
    }
    if (is.null(cfg$regions[[as.character(j$region)]])) {
      problems <- c(problems, sprintf("%s: region %s is not listed under `regions`", id, j$region))
    }
    if (!file.exists(j$crosswalk)) {
      problems <- c(problems, sprintf("%s: crosswalk file not found: %s", id, j$crosswalk))
    }
    values <- vapply(j$water_types, `[[`, "", "value")
    if (!all(j$default_water_type %in% values)) {
      problems <- c(problems, sprintf("%s: default_water_type is not one of its water_types", id))
    }
    # Values with no national default must come from the region or the
    # jurisdiction.
    have <- names(flatten_settings(jurisdiction_settings(cfg, id)$settings))
    miss <- setdiff(REQUIRED_SETTINGS, have)
    if (length(miss)) {
      problems <- c(problems, sprintf("%s: missing %s", id, paste(miss, collapse = ", ")))
    }
  }
  if (length(problems)) {
    stop("config/jurisdictions.yml:\n  ", paste(problems, collapse = "\n  "), call. = FALSE)
  }
  invisible(TRUE)
}

# A leaf is anything that is not a named list (scalars, vectors, and lists of
# records such as water_types are replaced whole, not merged).
is_branch <- function(x) is.list(x) && !is.null(names(x)) && all(nzchar(names(x)))

flatten_settings <- function(x, prefix = NULL) {
  out <- list()
  for (nm in names(x)) {
    key <- paste(c(prefix, nm), collapse = ".")
    if (is_branch(x[[nm]])) {
      out <- c(out, flatten_settings(x[[nm]], key))
    } else {
      out[[key]] <- x[[nm]]
    }
  }
  out
}

# Returns list(id, settings = merged list, source = named chr: key -> layer).
jurisdiction_settings <- function(cfg, id) {
  j <- cfg$jurisdictions[[id]]
  if (is.null(j)) stop("Unknown jurisdiction: ", id, call. = FALSE)
  reg <- cfg$regions[[as.character(j$region)]] %||% list()
  reg_name <- reg$name %||% paste("EPA Region", j$region)
  reg$name <- NULL

  layers <- list(cfg$defaults, reg, j)
  names(layers) <- c("National default", reg_name, j$name)

  merged <- Reduce(function(a, b) utils::modifyList(a, b), layers, list())
  source <- character(0)
  for (layer in names(layers)) {
    keys <- names(flatten_settings(layers[[layer]]))
    source[keys] <- layer
  }
  merged$region_name <- reg_name
  list(id = id, settings = merged, source = source)
}

# ── Water types ───────────────────────────────────────────────────────────────

water_type_choices <- function(s) {
  wt <- s$water_types
  c("All" = "all", stats::setNames(
    vapply(wt, `[[`, "", "value"),
    vapply(wt, `[[`, "", "label")
  ))
}

# Crosswalk USE_CLASS values selected by the given Water Type choices
# (excluding "all", which callers handle).
water_type_classes <- function(s, sel) {
  lookup <- stats::setNames(
    lapply(s$water_types, function(w) unlist(w$classes)),
    vapply(s$water_types, `[[`, "", "value")
  )
  unname(unique(unlist(lookup[intersect(sel, names(lookup))])))
}

# JavaScript condition for conditionalPanel(): true when any of the water
# types that need receiving-water inputs is selected.
receiving_water_condition <- function(s) {
  vals <- unlist(s$receiving_water_inputs_for)
  if (!length(vals)) return("false")
  tests <- sprintf("input.water_type_filter.indexOf('%s') >= 0", vals)
  sprintf(
    "Array.isArray(input.water_type_filter) && (%s)",
    paste(tests, collapse = " || ")
  )
}

# ── Landing page: map + tribal list ──────────────────────────────────────────

load_landing_map <- function(path = "config/landing_map.csv") {
  readr::read_csv(path, show_col_types = FALSE,
                  col_types = readr::cols(.default = "c"))
}

load_tribes <- function(path = "config/tribes_with_wqs.csv") {
  readr::read_csv(path, show_col_types = FALSE,
                  col_types = readr::cols(.default = "c"))
}

jurisdiction_map_svg <- function(map_df, cfg) {
  on_ids <- enabled_jurisdictions(cfg)
  esc <- htmltools::htmlEscape

  jur <- map_df[map_df$kind == "jurisdiction", ]
  jur$on <- jur$id %in% on_ids
  jur <- jur[order(jur$on), ] # available shapes drawn last (on top)
  shapes <- sprintf(
    paste0(
      '<path class="jur %s" data-id="%s" data-name="%s" data-region="%s" ',
      '%s d="%s"/>'
    ),
    ifelse(jur$on, "on", "off"), jur$id, esc(jur$name, TRUE), jur$region,
    ifelse(
      jur$on,
      sprintf('tabindex="0" role="button" aria-label="%s, available"', esc(jur$name, TRUE)),
      sprintf('aria-label="%s, not yet available"', esc(jur$name, TRUE))
    ),
    jur$d
  )

  reg <- map_df[map_df$kind == "region", ]
  outlines <- sprintf('<path class="region-outline" d="%s"/>', reg$d)

  lab <- map_df[map_df$kind == "region_label", ]
  xy <- do.call(rbind, strsplit(lab$d, ","))
  labels <- sprintf(
    '<text class="region-label" x="%s" y="%s">R%s</text>',
    xy[, 1], xy[, 2], lab$name
  )

  ins <- map_df[map_df$kind == "inset", ]
  b <- matrix(as.numeric(unlist(strsplit(ins$d, ","))), ncol = 4, byrow = TRUE)
  frames <- sprintf(
    paste0(
      '<rect class="inset-frame" x="%s" y="%s" width="%s" height="%s" rx="4"/>',
      '<text class="inset-label" x="%s" y="%s">%s</text>'
    ),
    b[, 1], b[, 2], b[, 3], b[, 4],
    b[, 1] + b[, 3] / 2, b[, 2] + b[, 4] + 12, esc(ins$name)
  )

  htmltools::HTML(paste0(
    '<svg class="jmap" viewBox="0 0 960 590" role="group" ',
    'aria-label="Map of states and territories">',
    paste(frames, collapse = ""),
    '<g class="jmap-shapes">', paste(shapes, collapse = ""),
    '<g class="jmap-regions">', paste(outlines, collapse = ""),
    paste(labels, collapse = ""), "</g></g></svg>"
  ))
}

tribe_list_ui <- function(tribes, cfg) {
  on_ids <- enabled_jurisdictions(cfg)
  tribes$region <- as.integer(tribes$region)
  tribes <- tribes[order(tribes$region, tribes$name), ]
  groups <- split(tribes, tribes$region)
  htmltools::tagList(lapply(names(groups), function(r) {
    g <- groups[[r]]
    htmltools::div(
      class = "tribe-group",
      htmltools::div(class = "tribe-region", paste("Region", r)),
      lapply(seq_len(nrow(g)), function(i) {
        on <- g$id[i] %in% on_ids
        htmltools::tags$button(
          type = "button",
          class = paste("tribe-item", if (on) "on" else "off"),
          `data-id` = g$id[i],
          `data-name` = g$name[i],
          disabled = if (!on) NA,
          `aria-label` = if (on) g$name[i] else paste0(g$name[i], ", not yet available"),
          g$name[i]
        )
      })
    )
  }))
}

# ── Info modal ────────────────────────────────────────────────────────────────

jurisdiction_info_modal <- function(js, crosswalk = NULL) {
  s <- js$settings
  src <- js$source
  fmt <- function(x) if (is.numeric(x)) format(x, drop0trailing = TRUE) else as.character(x)
  row <- function(label, key, unit = "") {
    val <- s
    for (k in strsplit(key, ".", fixed = TRUE)[[1]]) val <- val[[k]]
    htmltools::tags$tr(
      htmltools::tags$td(label),
      htmltools::tags$td(paste0(fmt(val), unit)),
      htmltools::tags$td(class = "text-muted", src[[key]] %||% "")
    )
  }
  settings_table <- function(...) {
    htmltools::tags$table(
      class = "table table-sm",
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th("Setting"), htmltools::tags$th("Default"),
        htmltools::tags$th("Set by")
      )),
      htmltools::tags$tbody(...)
    )
  }

  n_crit <- if (!is.null(crosswalk)) dplyr::n_distinct(crosswalk$CRITERION_ID) else NA
  n_codes <- if (!is.null(crosswalk)) dplyr::n_distinct(crosswalk$parameter_code) else NA

  wt_rows <- lapply(s$water_types, function(w) {
    htmltools::tags$tr(
      htmltools::tags$td(w$label),
      htmltools::tags$td(paste(unlist(w$classes), collapse = "; "))
    )
  })

  shiny::modalDialog(
    title = paste(s$name, "settings"),
    size = "l",
    easyClose = TRUE,
    footer = shiny::modalButton("Close"),
    htmltools::p(
      htmltools::tags$b(s$region_name), " · ",
      tools::toTitleCase(s$type), " · ",
      "Permits starting with ", paste(unlist(s$permit_prefixes), collapse = ", ")
    ),
    htmltools::h5("Water quality standards"),
    htmltools::p(
      htmltools::tags$a(href = s$wqs$url, target = "_blank", s$wqs$title),
      htmltools::br(),
      if (!is.na(n_crit)) {
        sprintf(
          "Crosswalk: %s criteria matched to %s ICIS parameter codes (%s)",
          format(n_crit, big.mark = ","), format(n_codes, big.mark = ","),
          s$crosswalk
        )
      }
    ),
    htmltools::h5("Reasonable potential defaults"),
    htmltools::p(class = "text-muted small",
      "You can change these for a single analysis on the settings page."),
    settings_table(
      row("Dilution ratio", "rp.dilution_ratio"),
      row("Confidence level", "rp.confidence_level"),
      row("Target percentile", "rp.target_percentile")
    ),
    htmltools::h5("Receiving water defaults"),
    htmltools::p(class = "text-muted small", sprintf(
      "Shown when Water Type includes: %s.",
      paste(unlist(s$receiving_water_inputs_for), collapse = ", ")
    )),
    settings_table(
      row("Hardness", "receiving_water.hardness_mg_l", " mg/L as CaCO3"),
      row("pH", "receiving_water.ph_su", " SU"),
      row("Temperature", "receiving_water.temperature_c", " °C")
    ),
    htmltools::h5("Water types"),
    htmltools::tags$table(
      class = "table table-sm",
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th("Choice"), htmltools::tags$th("Criteria classes used")
      )),
      htmltools::tags$tbody(wt_rows)
    ),
    htmltools::p(class = "small", "Default: ", htmltools::tags$b(
      names(water_type_choices(s))[water_type_choices(s) == s$default_water_type]
    )),
    if (!is.null(s$notes)) htmltools::tagList(
      htmltools::h5("Notes"), htmltools::p(s$notes)
    ),
    htmltools::h5("Fixed in this version"),
    htmltools::tags$ul(
      class = "small",
      htmltools::tags$li(
        "Coefficient of variation: 0.6 when there are fewer than 10 samples, ",
        "otherwise calculated from the data (TSD)."
      ),
      htmltools::tags$li(
        "Settings come from config/jurisdictions.yml. Ask the tool ",
        "maintainers to change a default."
      )
    )
  )
}
