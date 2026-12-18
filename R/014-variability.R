# Well-level summaries and condition-level variance components.
.pre_variability_check <- function(x) {
  if (!is(x, "PlateReaderExperiment")) .pre_abort("x must be a PlateReaderExperiment.")
  if ("n_source_samples" %in% names(x@sampleData)) {
    .pre_abort("Use well-level data before average_by_group(); original wells cannot be recovered.")
  }
}

.pre_variability_plate_ids <- function(df) {
  id <- if ("plate_id" %in% names(df)) as.character(df$plate_id) else
    rep(NA_character_, nrow(df))
  missing <- is.na(id) | !nzchar(id)
  if ("experiment_id" %in% names(df)) {
    id[missing] <- as.character(df$experiment_id[missing])
  }
  id[is.na(id) | !nzchar(id)] <- "plate1"
  id
}

# Use integer group labels to avoid ambiguous composite keys (e.g. values
# containing punctuation), and retain first-occurrence order.
.pre_variability_groups <- function(df, columns) {
  if (!nrow(df)) return(list())
  if (!length(columns)) return(list(seq_len(nrow(df))))
  if (anyNA(df[, columns, drop = FALSE])) {
    .pre_abort("Grouping columns contain missing values: %s.", paste(columns, collapse = ", "))
  }
  codes <- lapply(df[, columns, drop = FALSE], function(z) match(z, unique(z)))
  key <- do.call(paste, c(codes, sep = ":"))
  unname(split(seq_len(nrow(df)), factor(key, levels = unique(key))))
}

.pre_variability_group_cols <- function(df, by) {
  if (is.null(by)) return(character())
  if (!is.character(by) || anyNA(by) || any(!nzchar(by))) {
    .pre_abort("'by' must be NULL or a character vector of grouping columns.")
  }
  missing <- setdiff(by, names(df))
  if (length(missing)) .pre_abort("Unknown grouping column(s): %s.", paste(missing, collapse = ", "))
  unique(by)
}

.pre_variability_logical <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) .pre_abort("'%s' must be TRUE or FALSE.", name)
}

.pre_variability_conf <- function(conf_level) {
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      !is.finite(conf_level) || conf_level <= 0 || conf_level >= 1) {
    .pre_abort("'conf_level' must be between 0 and 1.")
  }
  stats::qnorm((1 + conf_level) / 2)
}

.pre_variability_cv <- function(sd, mean) {
  if (!is.finite(mean) || mean <= 0 || !is.finite(sd)) NA_real_ else 100 * sd / mean
}

#' Summarise individual within-well position measurements
#'
#' Returns one row per sample, channel and time, including the number of
#' finite positions, mean, sample SD, CV in percent, and log-scale summaries
#' when all usable values are positive. Spatial dispersion is not necessarily
#' instrument repeatability. Work with the unaggregated assay.
#' @param x PlateReaderExperiment.
#' @param samples,channels,times,positions Optional dimension selectors.
#' @param na.rm Ignore missing and non-finite position values. If FALSE,
#'   summaries with any missing position are NA.
#' @return A data frame with one row per well, channel and time.
#' @export
well_variability <- function(x, samples = NULL, channels = NULL, times = NULL,
                             positions = NULL, na.rm = TRUE) {
  .pre_variability_check(x)
  .pre_variability_logical(na.rm, "na.rm")
  x <- subset(x, samples = samples, channels = channels, times = times, positions = positions)
  d <- dim(x)
  dn <- dimnames(x)
  out <- expand.grid(sample_id = dn[[1L]], channel_id = dn[[2L]], time_id = dn[[3L]],
                     KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  n <- nrow(out)
  out$n_positions_total <- rep.int(d[[4L]], n)
  out$n_positions <- integer(n)
  out$n_nonpositive <- integer(n)
  out$mean <- out$sd <- out$cv <- out$log_mean <- out$log_sd <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    v <- x@data[out$sample_id[i], out$channel_id[i], out$time_id[i], ]
    usable <- is.finite(v)
    out$n_positions[i] <- sum(usable)
    out$n_nonpositive[i] <- sum(v[usable] <= 0)
    if ((!na.rm && any(!usable)) || !any(usable)) next
    v <- v[usable]
    out$mean[i] <- mean(v)
    if (length(v) > 1L) out$sd[i] <- stats::sd(v)
    out$cv[i] <- .pre_variability_cv(out$sd[i], out$mean[i])
    if (all(v > 0)) {
      lv <- log(v)
      out$log_mean[i] <- mean(lv)
      if (length(lv) > 1L) out$log_sd[i] <- stats::sd(lv)
    }
  }
  out <- .pre_attach_by_match(out, x@sampleData, "sample_id")
  out <- .pre_attach_by_match(out, x@design, "sample_id")
  out <- .pre_attach_by_match(out, x@timeData, "time_id")
  out$plate_id <- .pre_variability_plate_ids(out)
  rownames(out) <- NULL
  out
}

# Estimate a common within-well variance by pooling residual sums of squares.
# Under independent, homoscedastic position errors, the expected unweighted
# variance of well means is between-well variance + within variance * mean(1/m).
.pre_variability_components <- function(means, sds, sizes, z) {
  n <- length(means)
  df <- sum(pmax(sizes - 1L, 0L)[is.finite(sds)])
  intra <- if (df > 0) sqrt(sum((sizes[is.finite(sds)] - 1) * sds[is.finite(sds)]^2) / df) else NA_real_
  inter <- if (n >= 2L) stats::sd(means) else NA_real_
  center <- if (n) mean(means) else NA_real_
  sampling_var <- if (n && is.finite(intra)) intra^2 * mean(1 / sizes) else NA_real_
  component <- if (is.finite(inter) && is.finite(sampling_var)) inter^2 - sampling_var else NA_real_
  list(mean = center, within_df = df, pooled_within_sd = intra,
       interwell_sd = inter, between_well_variance_raw = component,
       between_well_sd = if (is.finite(component)) sqrt(max(0, component)) else NA_real_,
       within_position_limit = sqrt(2) * z * intra,
       position_mean_sampling_limit = sqrt(2) * z * sqrt(sampling_var),
       interwell_limit = sqrt(2) * z * inter)
}

#' Summarise intra- and inter-well variability by experimental condition
#'
#' Pools within-well sample variances using their residual degrees of freedom,
#' and estimates inter-well variation from the unweighted well means.
#' The adjusted between-well variance is the inter-well variance minus the
#' expected contribution of position sampling (truncated at zero for the SD).
#' Difference thresholds use the normal approximation and are descriptive,
#' not tests of treatment differences or direct test-retest repeatability.
#' @param x PlateReaderExperiment.
#' @param by Design or sample column(s) defining conditions; NULL pools conditions.
#' @param by_plate Keep plates separate (default). FALSE pools wells across plates,
#'   potentially confounding within-plate and between-plate variability.
#' @param samples,channels,times,positions Optional dimension selectors.
#' @param na.rm Ignore missing and non-finite readings.
#' @param conf_level Probability used for difference thresholds (default 0.95).
#' @return A data frame per condition, plate (by default), channel and time.
#' @export
group_variability <- function(x, by = "group", by_plate = TRUE,
                              samples = NULL, channels = NULL, times = NULL,
                              positions = NULL, na.rm = TRUE, conf_level = 0.95) {
  .pre_variability_logical(by_plate, "by_plate")
  z <- .pre_variability_conf(conf_level)
  w <- well_variability(x, samples, channels, times, positions, na.rm)
  by <- .pre_variability_group_cols(w, by)
  keys <- unique(c(by, if (by_plate) "plate_id", "channel_id", "time_id"))
  groups <- .pre_variability_groups(w, keys)
  if (!length(groups)) .pre_abort("No wells selected.")
  out <- lapply(groups, function(idx) {
    row <- w[idx[1L], keys, drop = FALSE]
    d <- w[idx, , drop = FALSE]
    good <- is.finite(d$mean)
    row$n_wells_total <- nrow(d)
    row$n_wells <- sum(good)
    row$n_positions <- sum(d$n_positions[good])
    row$min_positions <- if (any(good)) min(d$n_positions[good]) else NA_integer_
    row$max_positions <- if (any(good)) max(d$n_positions[good]) else NA_integer_
    # Strict missing-data mode does not silently omit any incomplete well.
    use <- d[good, , drop = FALSE]
    if (!na.rm && any(!good)) use <- use[FALSE, , drop = FALSE]
    raw <- .pre_variability_components(use$mean, use$sd, use$n_positions, z)
    for (nm in names(raw)) row[[nm]] <- raw[[nm]]
    row$pooled_within_cv <- .pre_variability_cv(raw$pooled_within_sd, raw$mean)
    row$interwell_cv <- .pre_variability_cv(raw$interwell_sd, raw$mean)
    row$between_well_cv <- .pre_variability_cv(raw$between_well_sd, raw$mean)
    # Ratios on the log scale are only estimated when all included well
    # readings are positive, never by selectively discarding nonpositive data.
    positive <- nrow(use) > 0L && all(is.finite(use$log_mean))
    lg <- if (positive) .pre_variability_components(use$log_mean, use$log_sd, use$n_positions, z) else
      .pre_variability_components(numeric(), numeric(), integer(), z)
    row$log_geometric_mean <- if (positive) exp(lg$mean) else NA_real_
    row$pooled_within_log_sd <- lg$pooled_within_sd
    row$interwell_log_sd <- lg$interwell_sd
    row$between_well_log_sd <- lg$between_well_sd
    row$within_position_ratio <- exp(lg$within_position_limit)
    row$position_mean_sampling_ratio <- exp(lg$position_mean_sampling_limit)
    row$interwell_ratio <- exp(lg$interwell_limit)
    row$conf_level <- conf_level
    row
  })
  out <- do.call(rbind, out)
  out <- .pre_attach_by_match(out, x@timeData, "time_id")
  rownames(out) <- NULL
  out
}
