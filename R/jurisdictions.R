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
    if (is.null(cfg$regions[[as.character(cfg$jurisdictions[[id]]$region)]])) {
      problems <- c(problems, sprintf(
        "%s: region %s is not listed under `regions`", id,
        cfg$jurisdictions[[id]]$region %||% "(none)"
      ))
      next
    }
    # Checked after merging, so a value may come from the region.
    j <- jurisdiction_settings(cfg, id)$settings
    need <- c("name", "type", "region", "permit_prefixes", "crosswalk", "wqs",
              "water_types", "default_water_type")
    miss <- setdiff(need, names(j))
    if (length(miss)) {
      problems <- c(problems, sprintf("%s: missing %s", id, paste(miss, collapse = ", ")))
      next
    }
    if (!file.exists(j$crosswalk)) {
      problems <- c(problems, sprintf("%s: crosswalk file not found: %s", id, j$crosswalk))
    }
    values <- vapply(j$water_types, `[[`, "", "value")
    if (!all(unlist(j$default_water_type) %in% values)) {
      problems <- c(problems, sprintf("%s: default_water_type is not one of its water_types", id))
    }
    # A rule's select value that is not one of the jurisdiction's water
    # types is ignored (Idaho inherits the marine rule but has no marine
    # choice), but a rule without one is a mistake.
    rules <- j$attains$water_type_rules
    if (length(rules) && !all(vapply(rules, function(r) is.character(r[["select"]]), logical(1)))) {
      problems <- c(problems, sprintf("%s: every attains.water_type_rules entry needs a select value", id))
    }
    # Values with no national default must come from the region or the
    # jurisdiction.
    have <- names(flatten_settings(j))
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

# Merge `b` over `a`: named groups (rp, receiving_water, wqs) merge key by
# key; anything else, including lists of records, is replaced whole.
# utils::modifyList() is not used because it merges unnamed lists element
# by element, so a jurisdiction could not replace its region's water_types.
merge_settings <- function(a, b) {
  for (nm in names(b)) {
    if (is_branch(a[[nm]]) && is_branch(b[[nm]])) {
      a[[nm]] <- merge_settings(a[[nm]], b[[nm]])
    } else {
      a[nm] <- list(b[[nm]])
    }
  }
  a
}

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

  merged <- Reduce(merge_settings, layers, list())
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

# For jurisdictions with use_classes_as_choices: true, add one Water Type
# choice per crosswalk use class that no configured choice (or
# always_include_classes) already covers. States list many designated uses
# and named water bodies (Oregon has more than 30), so these come from the
# data instead of being typed into the settings file. The full list is
# written into the jurisdiction's own entry; added choices carry auto: true.
add_use_class_choices <- function(cfg, crosswalks) {
  for (id in intersect(enabled_jurisdictions(cfg), names(crosswalks))) {
    s <- jurisdiction_settings(cfg, id)$settings
    if (!isTRUE(s$use_classes_as_choices)) next
    covered <- c(
      unlist(lapply(s$water_types, function(w) unlist(w$classes))),
      unlist(s$always_include_classes)
    )
    cls <- crosswalks[[id]]$USE_CLASS_NAME_LOCATION_ETC
    extra <- sort(setdiff(unique(cls[!is.na(cls) & nzchar(cls)]), covered))
    added <- lapply(extra, function(x) {
      list(label = x, value = x, classes = list(x), auto = TRUE)
    })
    cfg$jurisdictions[[id]]$water_types <- c(s$water_types, added)
  }
  cfg
}

# Criteria left out of each generated state crosswalk, by reason
# (written by other/build_state_crosswalks.py). Empty if the file is absent.
load_crosswalk_gaps <- function(path = "data/crosswalks/build_summary.csv") {
  if (!file.exists(path)) return(NULL)
  readr::read_csv(path, show_col_types = FALSE,
                  col_types = readr::cols(.default = "c"))
}

# ── Criteria updates ──────────────────────────────────────────────────────────
# update_wqs.R logs every change to EPA's criteria spreadsheet in
# data/wqs_changes.csv (one row per criterion). The app shows a jurisdiction's
# changes on its page strip for WQS_NOTICE_DAYS after they were picked up, and
# in its settings modal after that.

load_wqs_changes <- function(path = "data/wqs_changes.csv") {
  if (!file.exists(path)) return(NULL)
  x <- readr::read_csv(path, show_col_types = FALSE, na = "",
                       col_types = readr::cols(.default = "c"))
  x$in_app <- x$in_app %in% "TRUE"
  x$detected_date <- as.Date(substr(x$detected, 1, 10))
  x
}

# One row per update for one jurisdiction, newest first.
wqs_update_summary <- function(changes, id) {
  if (is.null(changes)) return(NULL)
  x <- changes[changes$entity %in% id, , drop = FALSE]
  if (!nrow(x)) return(NULL)
  s <- do.call(rbind, lapply(split(x, x$update_id), function(u) {
    data.frame(
      update_id = u$update_id[1],
      detected_date = u$detected_date[1],
      epa_report_date = u$epa_report_date[1],
      n = nrow(u),
      n_in_app = sum(u$in_app),
      stringsAsFactors = FALSE
    )
  }))
  s[order(s$update_id, decreasing = TRUE), , drop = FALSE]
}

# Updates picked up in the last `days` days.
recent_wqs_updates <- function(changes, id, days, today = Sys.Date()) {
  s <- wqs_update_summary(changes, id)
  if (is.null(s)) return(NULL)
  s <- s[s$detected_date >= today - days, , drop = FALSE]
  if (nrow(s)) s else NULL
}

fmt_day <- function(x) {
  d <- as.Date(substr(x, 1, 10))
  ifelse(is.na(d), as.character(x), format(d, "%B %e, %Y") |> sub(pattern = "  ", replacement = " "))
}

wqs_update_sentence <- function(u) {
  sprintf(
    "%s: EPA's criteria spreadsheet of %s changed %d %s%s.",
    fmt_day(u$detected_date), fmt_day(u$epa_report_date), u$n,
    ifelse(u$n == 1, "criterion", "criteria"),
    ifelse(u$n_in_app > 0,
           ifelse(u$n == 1, ", used by this tool",
                  sprintf(", %d of them used by this tool", u$n_in_app)),
           "")
  )
}

WQS_CHANGE_LABEL <- c(added = "New", removed = "Removed", revised = "Revised",
                      changed = "Changed")

# Table of one jurisdiction's changes in the given updates.
wqs_changes_table <- function(changes, id, update_ids) {
  x <- changes[changes$entity %in% id & changes$update_id %in% update_ids, , drop = FALSE]
  x <- x[order(!x$in_app, tolower(x$pollutant)), , drop = FALSE]
  esc <- function(v) ifelse(is.na(v) | v == "", "—", v)
  htmltools::div(
    class = "wqs-changes",
    htmltools::tags$table(
      class = "table table-sm",
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th("Change"), htmltools::tags$th("Pollutant"),
        htmltools::tags$th("Criterion"), htmltools::tags$th("Use class"),
        htmltools::tags$th("Before"), htmltools::tags$th("After"),
        htmltools::tags$th("Used by this tool")
      )),
      htmltools::tags$tbody(lapply(seq_len(nrow(x)), function(i) {
        htmltools::tags$tr(
          htmltools::tags$td(WQS_CHANGE_LABEL[[x$change[i]]] %||% x$change[i]),
          htmltools::tags$td(
            x$pollutant[i],
            if (!is.na(x$details[i]) && nzchar(x$details[i])) {
              htmltools::div(class = "small text-muted", x$details[i])
            }
          ),
          htmltools::tags$td(esc(x$criterion_type[i])),
          htmltools::tags$td(esc(x$use_class[i])),
          htmltools::tags$td(esc(x$old_value[i])),
          htmltools::tags$td(esc(x$new_value[i])),
          htmltools::tags$td(if (x$in_app[i]) "Yes" else "No")
        )
      }))
    )
  )
}

# `hand_maintained`: the jurisdiction's crosswalk is edited by hand (Puerto
# Rico), so the tool keeps the old criteria until it is updated.
wqs_changes_modal <- function(changes, id, name, update_ids, hand_maintained = FALSE) {
  s <- wqs_update_summary(changes, id)
  s <- s[s$update_id %in% update_ids, , drop = FALSE]
  shiny::modalDialog(
    title = paste(name, "criteria updates"),
    size = "xl",
    easyClose = TRUE,
    footer = shiny::modalButton("Close"),
    htmltools::p(
      "EPA revises its state criteria spreadsheet as it approves new or ",
      "revised standards. These changes were picked up from it. Rows marked ",
      htmltools::tags$b("Used by this tool"), " change the criteria the RP ",
      "analysis compares against; the others are criteria the tool can't ",
      "use yet (equations, no ICIS code) and may show on the Needs Attention tab."
    ),
    if (hand_maintained) {
      htmltools::div(
        class = "alert alert-warning",
        "This jurisdiction's crosswalk is maintained by hand. Until the tool ",
        "maintainers apply these changes, the RP analysis uses the criteria ",
        "in the Before column."
      )
    },
    lapply(seq_len(nrow(s)), function(i) {
      htmltools::tagList(
        htmltools::h5(wqs_update_sentence(s[i, ])),
        wqs_changes_table(changes, id, s$update_id[i])
      )
    })
  )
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

jurisdiction_info_modal <- function(js, crosswalk = NULL, gaps = NULL,
                                    wqs_changes = NULL) {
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

  n_crit <- if (!is.null(crosswalk)) dplyr::n_distinct(stats::na.omit(crosswalk$CRITERION_ID)) else NA
  n_codes <- if (!is.null(crosswalk)) {
    codes <- crosswalk$parameter_code[!is.na(crosswalk$CRITERION_ID)]
    dplyr::n_distinct(stats::na.omit(codes[codes != "000NA"]))
  } else {
    NA
  }

  is_auto <- vapply(s$water_types, function(w) isTRUE(w$auto), logical(1))
  wt_rows <- lapply(s$water_types[!is_auto], function(w) {
    htmltools::tags$tr(
      htmltools::tags$td(w$label),
      htmltools::tags$td(paste(unlist(w$classes), collapse = "; "))
    )
  })
  if (length(unlist(s$always_include_classes))) {
    wt_rows <- c(wt_rows, list(htmltools::tags$tr(
      htmltools::tags$td(htmltools::tags$i("Always included")),
      htmltools::tags$td(paste(unlist(s$always_include_classes), collapse = "; "))
    )))
  }
  if (any(is_auto)) {
    wt_rows <- c(wt_rows, list(htmltools::tags$tr(
      htmltools::tags$td(htmltools::tags$i(sprintf(
        "%d more choices", sum(is_auto)
      ))),
      htmltools::tags$td(paste0(
        "Each designated use or named water body with its own criteria ",
        "(for example, ", s$water_types[is_auto][[1]]$label, "). ",
        "Add the ones that apply to the receiving water."
      ))
    )))
  }

  # Criteria from the national database that are not in this crosswalk.
  gap_ui <- NULL
  if (!is.null(gaps) && js$id %in% gaps$state) {
    g <- gaps[gaps$state == js$id, ]
    tot <- g[nzchar(g$criteria %||% "") & !is.na(g$criteria), ]
    why <- g[!is.na(g$reason) & nzchar(g$reason), ]
    gap_ui <- htmltools::tagList(
      htmltools::p(sprintf(
        "Built from EPA's criteria database: %s of %s criteria are included.",
        tot$kept[1], tot$criteria[1]
      )),
      htmltools::p("Left out (their parameters show on the Needs Attention tab, where you can enter a criterion):"),
      htmltools::tags$ul(
        class = "small",
        lapply(seq_len(nrow(why)), function(i) {
          htmltools::tags$li(sprintf("%s: %s", why$reason[i], why$n[i]))
        })
      )
    )
  }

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
    gap_ui,
    {
      u <- wqs_update_summary(wqs_changes, js$id)
      if (!is.null(u)) htmltools::tagList(
        htmltools::h6("Criteria updates"),
        htmltools::tags$ul(
          class = "small",
          lapply(seq_len(nrow(u)), function(i) htmltools::tags$li(wqs_update_sentence(u[i, ])))
        ),
        shiny::actionLink("show_wqs_changes_all", "See every change")
      )
    },
    htmltools::h5("Reasonable potential defaults"),
    htmltools::p(class = "text-muted small",
      "You can change these for a single analysis on the settings page."),
    settings_table(
      row("Dilution ratio", "rp.dilution_ratio"),
      row("Confidence level", "rp.confidence_level"),
      row("Target percentile", "rp.target_percentile")
    ),
    htmltools::h5("Receiving water defaults"),
    htmltools::p(class = "text-muted small", if (length(unlist(s$receiving_water_inputs_for))) {
      sprintf(
        "Shown when Water Type includes: %s.",
        paste(unlist(s$receiving_water_inputs_for), collapse = ", ")
      )
    } else {
      paste(
        "Not used yet: this jurisdiction's hardness- and pH-dependent",
        "criteria are equations the app does not compute in this version."
      )
    }),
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
