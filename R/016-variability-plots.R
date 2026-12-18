.pre_variability_require_plot <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    .pre_abort("Package 'ggplot2' is required for plotting. Install it with install.packages('ggplot2').")
  }
}

.pre_variability_condition_label <- function(d, by) {
  if (!length(by)) return(rep("All wells", nrow(d)))
  if (length(by) == 1L) return(as.character(d[[by]]))
  do.call(paste, c(lapply(by, function(nm) paste0(nm, "=", d[[nm]])), sep = " | "))
}

.pre_variability_coordinates <- function(d) {
  if (!"well" %in% names(d)) d$well <- d$sample_id
  d$well <- as.character(d$well)
  d$well[is.na(d$well) | !nzchar(d$well)] <- d$sample_id[is.na(d$well) | !nzchar(d$well)]
  row <- if ("plate_row_index" %in% names(d)) suppressWarnings(as.integer(d$plate_row_index)) else
    rep(NA_integer_, nrow(d))
  col <- if ("plate_column" %in% names(d)) suppressWarnings(as.integer(d$plate_column)) else
    rep(NA_integer_, nrow(d))
  for (i in which(is.na(row) | is.na(col))) {
    p <- tryCatch(.pre_split_well(d$well[i]), error = function(e) NULL)
    if (!is.null(p)) {
      if (is.na(row[i])) row[i] <- .pre_row_to_int(p$row)
      if (is.na(col[i])) col[i] <- p$column
    }
  }
  if (anyNA(row) || anyNA(col) || any(row < 1L | col < 1L)) {
    .pre_abort("Cannot infer plate coordinates; provide sampleData plate_row_index and plate_column or standard well IDs.")
  }
  d$plate_row_index <- row
  d$plate_column <- col
  coords <- unique(d[, c("sample_id", "plate_id", "plate_row_index", "plate_column")])
  if (anyDuplicated(coords[, c("plate_id", "plate_row_index", "plate_column")])) {
    .pre_abort("Multiple samples map to one well on a plate; provide distinct plate identifiers.")
  }
  d
}

.pre_variability_plate_grid <- function(d, plate_format, show_empty) {
  formats <- data.frame(format = c(6, 12, 24, 48, 96, 384, 1536),
                        rows = c(2, 3, 4, 6, 8, 16, 32),
                        columns = c(3, 4, 6, 8, 12, 24, 48))
  facets <- unique(d[, c("plate_id", "channel_id", "time_id")])
  if (!is.null(plate_format) &&
      (length(plate_format) != 1L || is.na(plate_format) || !plate_format %in% formats$format)) {
    .pre_abort("'plate_format' must be NULL or one of 6, 12, 24, 48, 96, 384, 1536.")
  }
  if (!show_empty) return(unique(d[, c(names(facets), "plate_row_index", "plate_column")]))
  do.call(rbind, lapply(seq_len(nrow(facets)), function(i) {
    plate <- d[d$plate_id == facets$plate_id[i], , drop = FALSE]
    r <- max(plate$plate_row_index); c <- max(plate$plate_column)
    eligible <- formats[formats$rows >= r & formats$columns >= c, , drop = FALSE]
    if (!is.null(plate_format)) {
      eligible <- eligible[eligible$format == plate_format, , drop = FALSE]
      if (!nrow(eligible)) .pre_abort("Observed coordinates do not fit the requested plate format.")
    }
    if (nrow(eligible)) {
      r <- eligible$rows[1L]; c <- eligible$columns[1L]
    }
    g <- expand.grid(plate_row_index = seq_len(r), plate_column = seq_len(c))
    for (nm in names(facets)) g[[nm]] <- facets[[nm]][i]
    g
  }))
}

.pre_variability_heatmap_scale <- function(diverging) {
  if (diverging) ggplot2::scale_fill_gradient2(low = "#739bcf", mid = "#f7f7f7",
                                              high = "#e08c6b", midpoint = 0, na.value = "grey90") else
    ggplot2::scale_fill_gradient(low = "#f7fbff", high = "#589cae", na.value = "grey90")
}

.pre_variability_format <- function(v) {
  ifelse(is.finite(v), format(signif(v, 3), trim = TRUE, scientific = FALSE), "NA")
}

#' Visualise well-level variability in the physical plate layout
#'
#' @param x PlateReaderExperiment.
#' @param metric Well mean, intra-well SD/CV, count of positions, or deviation
#'   from the same condition's plate-specific mean (absolute or percent).
#' @param by Design columns defining conditions for deviation plots.
#' @param samples,channels,times,positions Optional dimension selectors; times
#'   defaults to the first point, NULL selects all.
#' @param na.rm Ignore missing and non-finite readings.
#' @param show_empty Show the inferred/declared plate grid.
#' @param plate_format Optional standard number of wells.
#' @param show_labels Print well identifiers and metric values.
#' @param text_size Label size.
#' @return A ggplot object.
#' @export
plot_variability <- function(x, metric = c("within_cv", "within_sd", "mean",
                                          "condition_deviation", "condition_deviation_pct",
                                          "n_positions"),
                             by = "group", samples = NULL, channels = NULL,
                             times = 1L, positions = NULL, na.rm = TRUE,
                             show_empty = TRUE, plate_format = NULL,
                             show_labels = TRUE, text_size = 3) {
  .pre_variability_require_plot()
  metric <- match.arg(metric)
  .pre_variability_logical(show_empty, "show_empty")
  .pre_variability_logical(show_labels, "show_labels")
  d <- well_variability(x, samples, channels, times, positions, na.rm)
  if (!nrow(d)) .pre_abort("No wells selected.")
  d <- .pre_variability_coordinates(d)
  if (metric %in% c("condition_deviation", "condition_deviation_pct")) {
    by <- .pre_variability_group_cols(d, by)
    groups <- .pre_variability_groups(d, unique(c(by, "plate_id", "channel_id", "time_id")))
    d$condition_mean <- rep(NA_real_, nrow(d))
    d$condition_n <- integer(nrow(d))
    for (i in groups) {
      good <- is.finite(d$mean[i])
      d$condition_n[i] <- sum(good)
      if (sum(good) >= 2L && (na.rm || all(good))) {
        d$condition_mean[i] <- mean(d$mean[i][good])
      }
    }
    d$condition_deviation <- d$mean - d$condition_mean
    d$condition_deviation_pct <- ifelse(d$condition_mean > 0,
                                         100 * d$condition_deviation / d$condition_mean, NA_real_)
  }
  column <- switch(metric, within_cv = "cv", within_sd = "sd", metric)
  d$.metric <- d[[column]]
  d$.label <- paste(d$well, .pre_variability_format(d$.metric), sep = "\n")
  grid <- .pre_variability_plate_grid(d, plate_format, show_empty)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = plate_column, y = plate_row_index)) +
    ggplot2::geom_tile(data = grid, fill = NA, colour = "grey75", width = .91, height = .91) +
    ggplot2::geom_tile(ggplot2::aes(fill = .metric),
                       colour = "grey45", width = .91, height = .91)
  if (show_labels) p <- p + ggplot2::geom_text(ggplot2::aes(label = .label), size = text_size)
  p +
    .pre_variability_heatmap_scale(metric %in% c("condition_deviation", "condition_deviation_pct")) +
    ggplot2::scale_x_continuous(breaks = seq_len(max(grid$plate_column)), position = "top") +
    ggplot2::scale_y_reverse(breaks = seq_len(max(grid$plate_row_index)),
                             labels = vapply(seq_len(max(grid$plate_row_index)), .pre_int_to_row, character(1L))) +
    ggplot2::coord_fixed() +
    ggplot2::facet_wrap(~ plate_id + channel_id + time_id) +
    ggplot2::labs(x = NULL, y = NULL, fill = switch(metric, within_cv = "Intra-well CV (%)",
      within_sd = "Intra-well SD", mean = "Well mean", n_positions = "Positions",
      condition_deviation = "Deviation from condition mean", condition_deviation_pct = "Deviation (%)")) +
    ggplot2::theme_minimal() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
}

#' Visualise the individual spatial readings inside selected wells
#'
#' @param x PlateReaderExperiment.
#' @param wells Physical well identifiers or sample IDs; NULL selects the first sample.
#' @param channels,times,positions Optional dimension selectors.
#' @param metric Raw signal, deviation from the well mean, or percent deviation.
#' @param show_labels Print the signal or deviation in tiles.
#' @param text_size Label size.
#' @return A ggplot object.
#' @export
plot_well <- function(x, wells = NULL, channels = NULL, times = 1L,
                       positions = NULL, metric = c("value", "deviation", "deviation_pct"),
                       show_labels = TRUE, text_size = 3) {
  .pre_variability_require_plot()
  .pre_variability_check(x)
  .pre_variability_logical(show_labels, "show_labels")
  metric <- match.arg(metric)
  sd <- sampleData(x)
  if (is.null(wells)) {
    if (!nrow(sd)) .pre_abort("No wells available.")
    ids <- sd$sample_id[1L]
  } else {
    labels <- if ("well" %in% names(sd)) as.character(sd$well) else sd$sample_id
    unknown <- setdiff(wells, c(labels, sd$sample_id))
    if (length(unknown)) .pre_abort("Unknown well or sample ID(s): %s.", paste(unknown, collapse = ", "))
    ids <- sd$sample_id[labels %in% wells | sd$sample_id %in% wells]
  }
  x <- subset(x, samples = ids, channels = channels, times = times, positions = positions)
  d <- as.data.frame(x, drop_na = FALSE, include_channel_metadata = FALSE,
                      include_acquisition_metadata = FALSE)
  if (!nrow(d)) .pre_abort("No positions selected.")
  pd <- positionData(x)
  if (!"grid_row" %in% names(pd)) pd$grid_row <- NA_integer_
  if (!"grid_column" %in% names(pd)) pd$grid_column <- NA_integer_
  row <- suppressWarnings(as.integer(pd$grid_row))
  col <- suppressWarnings(as.integer(pd$grid_column))
  for (i in which(is.na(row) | is.na(col))) {
    s <- strsplit(pd$position_id[i], ";", fixed = TRUE)[[1L]]
    if (length(s) == 2L) {
      if (is.na(row[i])) row[i] <- suppressWarnings(as.integer(s[1L]))
      if (is.na(col[i])) col[i] <- suppressWarnings(as.integer(s[2L]))
    } else if (nrow(pd) == 1L) {
      if (is.na(row[i])) row[i] <- 1L
      if (is.na(col[i])) col[i] <- 1L
    }
  }
  if (anyNA(row) || anyNA(col) || any(row < 1L | col < 1L) ||
      anyDuplicated(data.frame(row, col))) {
    .pre_abort("Physical read-position coordinates are missing or ambiguous.")
  }
  idx <- match(d$position_id, pd$position_id)
  d$.grid_row <- row[idx]; d$.grid_column <- col[idx]
  d$.metric <- d$value
  d$.metric[!is.finite(d$.metric)] <- NA_real_
  if (metric != "value") {
    groups <- .pre_variability_groups(d, c("sample_id", "channel_id", "time_id"))
    for (i in groups) {
      v <- d$.metric[i]
      center <- mean(v, na.rm = TRUE)
      d$.metric[i] <- if (metric == "deviation") v - center else
        if (is.finite(center) && center > 0) 100 * (v - center) / center else NA_real_
    }
  }
  d$.label <- .pre_variability_format(d$.metric)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .grid_column, y = .grid_row, fill = .metric)) +
    ggplot2::geom_tile(width = .91, height = .91, colour = "grey70")
  if (show_labels) p <- p + ggplot2::geom_text(ggplot2::aes(label = .label), size = text_size)
  p +
    .pre_variability_heatmap_scale(metric != "value") +
    ggplot2::scale_x_continuous(breaks = sort(unique(col)), position = "top") +
    ggplot2::scale_y_reverse(breaks = sort(unique(row))) +
    ggplot2::coord_fixed() +
    ggplot2::facet_wrap(~ sample_id + channel_id + time_id) +
    ggplot2::labs(x = "Position column", y = "Position row",
                  fill = switch(metric, value = "Signal", deviation = "Deviation",
                                deviation_pct = "Deviation (%)")) +
    ggplot2::theme_minimal() +
    ggplot2::theme(panel.grid = ggplot2::element_blank())
}

#' Plot intra- and inter-well variability over time
#'
#' @param x PlateReaderExperiment.
#' @param by Design column(s) defining conditions.
#' @param by_plate Keep plates separate (default).
#' @param metric CV, SD, or the corresponding absolute difference threshold.
#' @param samples,channels,times,positions Dimension selectors.
#' @param na.rm Ignore missing values.
#' @param conf_level Probability for difference thresholds.
#' @param time_unit Time axis units.
#' @return A ggplot object.
#' @export
plot_variability_timeseries <- function(x, by = "group", by_plate = TRUE,
                                          metric = c("cv", "sd", "difference_threshold"),
                                          samples = NULL, channels = NULL, times = NULL,
                                          positions = NULL, na.rm = TRUE, conf_level = .95,
                                          time_unit = c("seconds", "minutes", "hours")) {
  .pre_variability_require_plot()
  metric <- match.arg(metric)
  time_unit <- match.arg(time_unit)
  d <- group_variability(x, by, by_plate, samples, channels, times,
                          positions, na.rm, conf_level)
  d$.condition <- .pre_variability_condition_label(d, by)
  if (!"plate_id" %in% names(d)) d$plate_id <- "All plates"
  if ("observed_time_s" %in% names(d) && any(is.finite(d$observed_time_s))) {
    d$.plot_time <- d$observed_time_s
  } else if ("nominal_time_s" %in% names(d) && any(is.finite(d$nominal_time_s))) {
    d$.plot_time <- d$nominal_time_s
  } else if ("time_index" %in% names(d)) {
    d$.plot_time <- d$time_index - 1L
  } else d$.plot_time <- match(d$time_id, timeData(x)$time_id) - 1L
  d$.plot_time <- d$.plot_time / switch(time_unit, seconds = 1, minutes = 60, hours = 3600)
  fields <- switch(metric, cv = c("pooled_within_cv", "interwell_cv"),
                    sd = c("pooled_within_sd", "interwell_sd"),
                    difference_threshold = c("within_position_limit", "interwell_limit"))
  dd <- do.call(rbind, lapply(seq_along(fields), function(i) {
    z <- d
    z$.metric <- z[[fields[i]]]
    z$.level <- c("Intra-well", "Inter-well")[i]
    z
  }))
  dd$.plot_group <- interaction(dd$.condition, dd$.level, dd$plate_id, dd$channel_id, drop = TRUE)
  ggplot2::ggplot(dd, ggplot2::aes(x = .plot_time, y = .metric, colour = .condition,
                                  linetype = .level, group = .plot_group)) +
    ggplot2::geom_line(na.rm = TRUE) + ggplot2::geom_point(na.rm = TRUE) +
    ggplot2::facet_wrap(~ plate_id + channel_id, scales = "free_y") +
    ggplot2::labs(x = paste0("Time [", time_unit, "]"),
      y = switch(metric, cv = "CV (%)", sd = "SD", difference_threshold = "Difference threshold"),
      colour = "Condition", linetype = "Variability") +
    ggplot2::theme_bw()
}

#' Plot Bland-Altman agreement for paired acquisitions
#'
#' @param result Output of repeatability().
#' @param label_wells Label points by the first acquisition sample ID.
#' @return A ggplot object.
#' @export
plot_repeatability <- function(result, label_wells = FALSE) {
  .pre_variability_require_plot()
  if (!inherits(result, "PlateReaderRepeatability")) .pre_abort("result must come from repeatability().")
  .pre_variability_logical(label_wells, "label_wells")
  d <- result$pairs[result$pairs$complete, , drop = FALSE]
  if (!nrow(d)) .pre_abort("No complete pairs to plot.")
  s <- result$summary
  d$.condition <- .pre_variability_condition_label(d, result$settings$by)
  s$.condition <- .pre_variability_condition_label(s, result$settings$by)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = pair_mean, y = difference)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey75") +
    ggplot2::geom_hline(data = s, ggplot2::aes(yintercept = bias), colour = "#176c80", na.rm = TRUE) +
    ggplot2::geom_hline(data = s, ggplot2::aes(yintercept = loa_lower), linetype = "dashed", na.rm = TRUE) +
    ggplot2::geom_hline(data = s, ggplot2::aes(yintercept = loa_upper), linetype = "dashed", na.rm = TRUE) +
    ggplot2::geom_point()
  if (label_wells) p <- p + ggplot2::geom_text(ggplot2::aes(label = sample_id_x),
                                              vjust = -0.5, size = 3, check_overlap = TRUE)
  p +
    ggplot2::facet_wrap(~ channel_id + .condition, scales = "free") +
    ggplot2::labs(x = if (result$settings$scale == "log") "Mean log signal" else "Mean of paired well means",
      y = if (result$settings$scale == "log") "Log ratio (y/x)" else "Difference (y - x)",
      caption = sprintf("Solid line: bias; dashed lines: %.0f%% limits of agreement",
                        100 * result$settings$conf_level)) +
    ggplot2::theme_bw()
}
