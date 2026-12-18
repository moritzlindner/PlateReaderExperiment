#' Assess repeatability of paired well-mean acquisitions
#'
#' Compare exactly one time point in each object (or two time points within a
#' single object), matching wells by identifiers and channels by channel ID.
#' Differences are y minus x. Only equivalent acquisitions of stable samples
#' estimate test-retest repeatability; a changing signal is not measurement
#' noise. Neither high correlation nor a small mean bias establishes agreement.
#' @param x First PlateReaderExperiment.
#' @param y Second PlateReaderExperiment, or NULL to compare times within x.
#' @param time_x,time_y One time ID or index in each acquisition. Defaults to
#'   time 1 in x and time 2 (within x) or time 1 (separate y).
#' @param channels Optional channel selection.
#' @param positions Optional position selection used to calculate well means.
#' @param by Optional grouping columns for condition-specific estimates.
#' @param match_by Matching columns (besides channel_id). Defaults to sample_id
#'   within one object, plate_id and well across objects when well metadata
#'   exist, otherwise sample_id. Explicitly set well for corresponding wells
#'   on different physical plates.
#' @param scale Raw signal differences or natural log ratios of positive well means.
#' @param na.rm Omit incomplete pairs from estimates while retaining them in
#'   the pair table; FALSE rejects incomplete pairs.
#' @param conf_level Probability for normal limits of agreement and confidence intervals.
#' @return A list with summary, pairs, and settings. The summary includes bias,
#'   SD of differences, within-acquisition SD (equal independent errors),
#'   repeatability coefficient, limits of agreement, and confidence intervals
#'   for bias and the repeatability coefficient.
#' @export
repeatability <- function(x, y = NULL, time_x = 1L, time_y = NULL,
                          channels = NULL, positions = NULL, by = NULL,
                          match_by = NULL, scale = c("raw", "log"),
                          na.rm = TRUE, conf_level = 0.95) {
  .pre_variability_check(x)
  .pre_variability_logical(na.rm, "na.rm")
  z <- .pre_variability_conf(conf_level)
  scale <- match.arg(scale)
  same_object <- is.null(y)
  if (same_object) y <- x
  .pre_variability_check(y)
  if (is.null(time_y)) time_y <- if (same_object) 2L else 1L
  tx <- .pre_resolve(time_x, x@timeData$time_id, "time_x")
  ty <- .pre_resolve(time_y, y@timeData$time_id, "time_y")
  if (length(tx) != 1L || length(ty) != 1L) .pre_abort("Select exactly one time point for each acquisition.")
  if (same_object && tx == ty) .pre_abort("Select two distinct time points within the same object.")
  wx <- well_variability(x, channels = channels, times = tx, positions = positions, na.rm = na.rm)
  wy <- well_variability(y, channels = channels, times = ty, positions = positions, na.rm = na.rm)
  if (!nrow(wx) || !nrow(wy)) .pre_abort("Both acquisitions must contain selected wells and channels.")
  if (is.null(match_by)) {
    match_by <- if (!same_object && "well" %in% names(wx) && "well" %in% names(wy))
      c("plate_id", "well") else "sample_id"
  }
  if (!length(match_by)) .pre_abort("Specify at least one well-matching column.")
  match_by <- .pre_variability_group_cols(wx, match_by)
  .pre_variability_group_cols(wy, match_by)
  by <- .pre_variability_group_cols(wx, by)
  .pre_variability_group_cols(wy, by)
  if (any(match_by %in% c("channel_id", "time_id", "mean", "sd", "cv",
                          "log_mean", "log_sd", "n_positions", "n_positions_total"))) {
    .pre_abort("Match by well identifiers, not measurements, channel_id or time_id.")
  }
  keys <- c(match_by, "channel_id")
  if (anyNA(wx[, keys, drop = FALSE]) || anyNA(wy[, keys, drop = FALSE])) {
    .pre_abort("Matching columns contain missing identifiers.")
  }
  if (anyDuplicated(wx[, keys, drop = FALSE]) || anyDuplicated(wy[, keys, drop = FALSE])) {
    .pre_abort("Matching columns do not uniquely identify wells within channels; include plate or sample identifiers.")
  }
  extra_groups <- setdiff(by, keys)
  if (any(extra_groups %in% c("mean", "sd", "cv", "log_mean", "log_sd",
                               "n_positions", "sample_id", "time_id", "status",
                               "difference", "pair_mean", "complete"))) {
    .pre_abort("Use condition/design columns for 'by', not measurement or pair-summary columns.")
  }
  side <- function(w, suffix) {
    d <- w[, keys, drop = FALSE]
    for (nm in c("sample_id", "time_id", "mean", "n_positions", extra_groups)) {
      d[[paste0(nm, suffix)]] <- w[[nm]]
    }
    d[[paste0("present", suffix)]] <- TRUE
    d
  }
  pairs <- merge(side(wx, "_x"), side(wy, "_y"), by = keys, all = TRUE, sort = FALSE)
  px <- !is.na(pairs$present_x)
  py <- !is.na(pairs$present_y)
  for (nm in extra_groups) {
    vx <- pairs[[paste0(nm, "_x")]]
    vy <- pairs[[paste0(nm, "_y")]]
    if (any(px & is.na(vx)) || any(py & is.na(vy))) {
      .pre_abort("Grouping column '%s' contains missing values.", nm)
    }
    if (any(px & py & as.character(vx) != as.character(vy), na.rm = TRUE)) {
      .pre_abort("Matched wells have different values of grouping column '%s'.", nm)
    }
    combined <- as.character(vx)
    combined[!px] <- as.character(vy[!px])
    pairs[[nm]] <- combined
  }
  pairs$status <- ifelse(!px, "unmatched_y", ifelse(!py, "unmatched_x", "complete"))
  observed <- px & py & is.finite(pairs$mean_x) & is.finite(pairs$mean_y)
  pairs$status[px & py & !observed] <- "missing_measurement"
  pairs$complete <- observed
  if (scale == "log" && any(observed & (pairs$mean_x <= 0 | pairs$mean_y <= 0))) {
    .pre_abort("Log repeatability requires positive paired well means; filter inappropriate wells or use scale = 'raw'.")
  }
  if (any(!observed)) {
    message <- sprintf("%d of %d candidate well/channel pairs were incomplete; see pairs$status.",
                       sum(!observed), nrow(pairs))
    if (!na.rm) .pre_abort("%s", message)
    warning(message, call. = FALSE)
  }
  pairs$pair_mean <- pairs$difference <- rep(NA_real_, nrow(pairs))
  a <- pairs$mean_x[observed]
  b <- pairs$mean_y[observed]
  if (scale == "log") {
    a <- log(a); b <- log(b)
  }
  pairs$pair_mean[observed] <- (a + b) / 2
  pairs$difference[observed] <- b - a
  pairs$ratio <- rep(NA_real_, nrow(pairs))
  ratio_ok <- observed & pairs$mean_x > 0 & pairs$mean_y > 0
  pairs$ratio[ratio_ok] <- pairs$mean_y[ratio_ok] / pairs$mean_x[ratio_ok]

  keys_summary <- unique(c(by, "channel_id"))
  groups <- .pre_variability_groups(pairs, keys_summary)
  alpha <- 1 - conf_level
  summary <- do.call(rbind, lapply(groups, function(idx) {
    row <- pairs[idx[1L], keys_summary, drop = FALSE]
    d <- pairs$difference[idx][pairs$complete[idx]]
    n <- length(d)
    row$n_candidates <- length(idx)
    row$n_pairs <- n
    row$bias <- if (n) mean(d) else NA_real_
    row$sd_difference <- if (n >= 2L) stats::sd(d) else NA_real_
    row$within_acquisition_sd <- row$sd_difference / sqrt(2)
    row$repeatability_coefficient <- z * row$sd_difference
    row$loa_lower <- row$bias - row$repeatability_coefficient
    row$loa_upper <- row$bias + row$repeatability_coefficient
    row$bias_ci_lower <- row$bias_ci_upper <- row$rc_ci_lower <- row$rc_ci_upper <- NA_real_
    if (n >= 2L) {
      half <- stats::qt(1 - alpha/2, n - 1L) * row$sd_difference / sqrt(n)
      row$bias_ci_lower <- row$bias - half
      row$bias_ci_upper <- row$bias + half
      row$rc_ci_lower <- row$repeatability_coefficient *
        sqrt((n - 1L) / stats::qchisq(1 - alpha/2, n - 1L))
      row$rc_ci_upper <- row$repeatability_coefficient *
        sqrt((n - 1L) / stats::qchisq(alpha/2, n - 1L))
    }
    if (scale == "log") {
      row$bias_ratio <- exp(row$bias)
      row$repeatability_ratio <- exp(row$repeatability_coefficient)
      row$loa_ratio_lower <- exp(row$loa_lower)
      row$loa_ratio_upper <- exp(row$loa_upper)
    }
    row
  }))
  pairs[c("present_x", "present_y")] <- NULL
  rownames(pairs) <- rownames(summary) <- NULL
  structure(list(summary = summary, pairs = pairs,
                 settings = list(scale = scale, by = by, match_by = match_by,
                                 conf_level = conf_level,
                                 time_x = x@timeData$time_id[tx],
                                 time_y = y@timeData$time_id[ty])),
            class = "PlateReaderRepeatability")
}
