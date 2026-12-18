#' Describe Dose Rows Independently of Labels
#' @param sims Original simulations.
#' @return Row keys, numeric doses and a no-recommendation marker.
#' @keywords internal
#' @noRd
h_oc_dose_rows <- function(sims) {
  grid <- h_report_dose_grid(sims)
  tibble::tibble(
    row = c("none", as.character(grid)),
    dose = c(NA_real_, grid),
    none = c(TRUE, rep(FALSE, length(grid)))
  )
}

#' Assemble Structured Dose Identity for Dose-Indexed Report Cells
#' @param result Assembled reporting tibble.
#' @param selected Resolved statistic definitions.
#' @param x Source summary collection.
#' @return Metadata keyed by the report's semantic cell identities.
#' @keywords internal
#' @noRd
h_oc_cell_metadata <- function(result, selected, x) {
  detail <- inherits(result, "tbl_OCDetail")
  keys <- c("scenario", "stat", if (detail) "column")
  metadata <- dplyr::bind_rows(lapply(names(x@simulations), function(scenario) {
    dplyr::bind_rows(lapply(names(selected), function(id) {
      if (!isTRUE(selected[[id]]$dose_rows)) {
        return(NULL)
      }
      info <- h_oc_dose_rows(x@simulations[[scenario]])
      info$scenario <- scenario
      info$stat <- if (detail) id else paste0(id, "::", info$row)
      if (detail) {
        info$column <- info$row
      }
      info
    }))
  }))
  if (!nrow(metadata)) {
    return(metadata)
  }
  dplyr::semi_join(metadata, tibble::as_tibble(result)[keys], by = keys)
}

#' Resolve Highlight Rules to Semantic Cell Keys
#' @param result Assembled overview or detail tibble.
#' @param highlight Named list of rules, or NULL.
#' @param selected Resolved statistic definitions.
#' @param x Source summary collection.
#' @return The report with highlight specification and resolved annotations.
#' @keywords internal
#' @noRd
h_oc_highlight <- function(result, highlight, selected, x) {
  if (is.null(highlight) || (is.list(highlight) && !length(highlight))) {
    return(result)
  }
  if (
    !is.list(highlight) ||
      is.null(names(highlight)) ||
      anyNA(names(highlight)) ||
      any(!nzchar(names(highlight))) ||
      anyDuplicated(names(highlight)) ||
      !all(names(highlight) %in% names(selected))
  ) {
    stop("highlight must be a named list keyed by selected statistic IDs.")
  }
  detail <- inherits(result, "tbl_OCDetail")
  keys <- c("scenario", "stat", if (detail) "column")
  annotations <- result[FALSE, keys]
  annotations$role <- character()
  metadata <- attr(result, "cell_metadata")
  for (id in names(highlight)) {
    rule <- highlight[[id]]
    if (
      !is.character(rule) ||
        length(rule) != 1L ||
        is.na(rule) ||
        !rule %in% c("target_dose", "highest", "lowest")
    ) {
      stop("Highlight rules must be 'target_dose', 'highest', or 'lowest'.")
    }
    if (rule == "target_dose" && !isTRUE(selected[[id]]$dose_rows)) {
      stop(sprintf(
        "Statistic '%s' has no dose metadata for target highlighting.",
        id
      ))
    }
    ids <- if (detail) {
      id
    } else {
      names(attr(result, "stat_parents"))[
        attr(result, "stat_parents") == id
      ]
    }
    family <- result[result$stat %in% ids, ]
    if (
      !detail &&
        length(unique(family$stat)) < 2L &&
        !isTRUE(selected[[id]]$dose_rows)
    ) {
      stop(sprintf(
        "Statistic '%s' must have multiple rows for highlighting.",
        id
      ))
    }
    for (scenario in unique(family$scenario)) {
      cells <- family[family$scenario == scenario, ]
      available <- vapply(
        cells$value,
        function(value) {
          length(value) > 0L && is.finite(value[1L])
        },
        logical(1)
      ) &
        !is.na(cells$formatted)
      if (detail) {
        available <- available & !is.na(cells$dose)
      }
      if (rule == "target_dose") {
        sims <- x@simulations[[scenario]]
        grid <- h_report_dose_grid(sims)
        if (sims@data[[1L]]@placebo) {
          grid <- grid[-1L]
        }
        truths <- attr(result, "toxicity_scenarios")
        supplied_truth <- !detail && id == "true_toxicity" && !is.null(truths)
        target <- if (supplied_truth) truths@target else x@target
        if (!length(target)) {
          stop("Target-dose highlighting requires a target.")
        }
        truth <- if (supplied_truth) {
          truths@scenarios[[scenario]]
        } else {
          get_simulation_truth(sims)
        }
        probs <- h_toxicity_prob(truth, grid, scenario)
        target_doses <- h_true_mtd(grid, probs, target)
        info <- metadata[
          metadata$scenario == scenario & metadata$stat %in% ids,
        ]
        match_keys <- if (detail) "column" else "stat"
        info <- info[match(cells[[match_keys]], info[[match_keys]]), ]
        correct_none <- !detail &
          !is.na(info$none) &
          info$none &
          all(probs > max(target))
        chosen <- available & (info$dose %in% target_doses | correct_none)
        role <- ifelse(correct_none, "correct_no_recommendation", "target_dose")
      } else {
        values <- vapply(cells$value, function(value) value[1L], numeric(1))
        extreme <- if (any(available)) {
          if (rule == "highest") {
            max(values[available])
          } else {
            min(values[available])
          }
        } else {
          NA_real_
        }
        chosen <- available & !is.na(extreme) & values == extreme
        role <- rep(rule, nrow(cells))
      }
      chosen[is.na(chosen)] <- FALSE
      added <- cells[chosen, keys]
      added$role <- role[chosen]
      annotations <- dplyr::bind_rows(annotations, added)
    }
  }
  attr(result, "highlight") <- highlight
  attr(result, "cell_annotations") <- tibble::as_tibble(annotations)
  result
}

#' Match Retained Semantic Annotations to Report Cells
#' @param x Reporting tibble.
#' @return Annotations intersected with current cell identities.
#' @keywords internal
#' @noRd
h_highlight_retained <- function(x) {
  annotations <- attr(x, "cell_annotations")
  if (is.null(annotations)) {
    return(NULL)
  }
  keys <- c("scenario", "stat", if (inherits(x, "tbl_OCDetail")) "column")
  if (anyDuplicated(annotations[keys]) || anyNA(annotations[keys])) {
    stop("Highlight annotations require unique, nonmissing cell keys.")
  }
  dplyr::semi_join(annotations, tibble::as_tibble(x)[keys], by = keys)
}

#' Map Overview Annotations to Flat Display Coordinates
#' @param x Report tibble.
#' @param scenarios,ids Ordered scenario and statistic keys.
#' @param scenario_rows Whether scenarios occupy rows.
#' @param offset Number of identifier columns.
#' @return Display row/column coordinates and roles, or NULL.
#' @keywords internal
#' @noRd
h_highlight_overview <- function(x, scenarios, ids, scenario_rows, offset) {
  a <- h_highlight_retained(x)
  if (is.null(a)) {
    return(NULL)
  }
  tibble::tibble(
    row = if (scenario_rows) {
      match(a$scenario, scenarios)
    } else {
      match(a$stat, ids)
    },
    column = offset +
      if (scenario_rows) match(a$stat, ids) else match(a$scenario, scenarios),
    role = a$role
  )
}

#' Map Detail Annotations to Flat Display Coordinates
#' @param x Report tibble.
#' @param scenarios,ids,columns Ordered semantic cell keys.
#' @return Display row/column coordinates and roles, or NULL.
#' @keywords internal
#' @noRd
h_highlight_detail <- function(x, scenarios, ids, columns) {
  a <- h_highlight_retained(x)
  if (is.null(a)) {
    return(NULL)
  }
  tibble::tibble(
    row = (match(a$scenario, scenarios) - 1L) *
      length(ids) +
      match(a$stat, ids),
    column = 2L + match(a$column, columns),
    role = a$role
  )
}

#' Validate Portable Highlight Appearance
#' @param style Named list containing fill, color and bold.
#' @return Validated style with defaults filled in.
#' @keywords internal
#' @noRd
h_highlight_style <- function(style) {
  defaults <- list(fill = "#E2F0D9", color = "#000000", bold = TRUE)
  if (
    !is.list(style) ||
      (length(style) && is.null(names(style))) ||
      anyDuplicated(names(style)) ||
      !all(names(style) %in% names(defaults))
  ) {
    stop("highlight_style must be a named list of fill, color and bold.")
  }
  defaults[names(style)] <- style
  for (key in c("fill", "color")) {
    if (
      !is.character(defaults[[key]]) ||
        length(defaults[[key]]) != 1L ||
        is.na(defaults[[key]]) ||
        !grepl("^#[[:xdigit:]]{6}$", defaults[[key]])
    ) {
      stop(
        "Highlight colours must use six-digit hexadecimal notation, e.g. '#E2F0D9'."
      )
    }
  }
  assert_flag(defaults$bold)
  defaults
}

#' Apply Display Annotations to a gt Table
#' @param table A gt table.
#' @param annotations Display coordinates and roles.
#' @param columns Internal display column names.
#' @param style Portable appearance specification.
#' @return Styled gt table.
#' @keywords internal
#' @noRd
h_highlight_gt <- function(table, annotations, columns, style) {
  style <- h_highlight_style(style)
  if (!is.null(annotations)) {
    for (i in seq_len(nrow(annotations))) {
      table <- gt::tab_style(
        table,
        style = list(
          gt::cell_fill(color = style$fill),
          gt::cell_text(
            color = style$color,
            weight = if (style$bold) "bold" else "normal"
          )
        ),
        locations = gt::cells_body(
          columns = tidyselect::all_of(columns[annotations$column[i]]),
          rows = annotations$row[i]
        )
      )
    }
  }
  table
}
