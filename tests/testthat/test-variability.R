make_variability_experiment <- function() {
  dn <- list(sample = c("A1", "A2", "A3", "A4"), channel = "GFP",
             time = c("T1", "T2"), position = c("1;1", "1;2", "2;1"))
  a <- array(NA_real_, dim = c(4, 1, 2, 3), dimnames = dn)
  a["A1", 1, 1, ] <- c(1, 3, NA)
  a["A2", 1, 1, ] <- c(5, 7, 9)
  a["A3", 1, 1, ] <- c(10, 10, 10)
  a["A4", 1, 1, ] <- c(20, 20, 20)
  a["A1", 1, 2, ] <- c(2, 4, NA)
  a["A2", 1, 2, ] <- c(8, 10, 12)
  a["A3", 1, 2, ] <- c(11, 11, 11)
  a["A4", 1, 2, ] <- c(23, 23, 23)
  PlateReaderExperiment(a,
    sampleData = data.frame(sample_id = dn$sample, well = dn$sample,
                            plate_id = rep("P1", 4)),
    design = data.frame(sample_id = dn$sample, group = c("A", "A", "B", "B")),
    timeData = data.frame(time_id = dn$time, observed_time_s = c(0, 60)),
    positionData = data.frame(position_id = dn$position,
                               grid_row = c(1L, 1L, 2L), grid_column = c(1L, 2L, 1L)))
}

test_that("well variability retains the measured positions and handles missing reads", {
  x <- make_variability_experiment()
  w <- well_variability(x, times = 1L)
  expect_equal(nrow(w), 4L)
  expect_equal(w$n_positions, c(2L, 3L, 3L, 3L))
  expect_equal(w$n_positions_total, rep(3L, 4))
  expect_equal(w$mean, c(2, 7, 10, 20))
  expect_equal(w$sd, c(sqrt(2), 2, 0, 0))
  expect_equal(w$cv[1], 100 * sqrt(2)/2)
  expect_equal(w$log_mean[1], mean(log(c(1, 3))))
  expect_true(is.na(well_variability(x, times = 1L, na.rm = FALSE)$mean[1]))
  single <- well_variability(x, positions = 1L, times = 1L)
  expect_true(all(is.na(single$sd)))
  expect_true(all(is.na(single$cv)))
  expect_error(well_variability(average_by_group(x)), "before average_by_group")
})

test_that("group variance components account for unequal within-well counts", {
  x <- make_variability_experiment()
  g <- group_variability(x, times = 1L)
  a <- g[g$group == "A", ]
  pooled <- sqrt(10 / 3)
  inter <- stats::sd(c(2, 7))
  expect_equal(a$n_wells, 2L)
  expect_equal(a$n_positions, 5L)
  expect_equal(a$within_df, 3)
  expect_equal(a$pooled_within_sd, pooled)
  expect_equal(a$interwell_sd, inter)
  expect_equal(a$between_well_variance_raw, inter^2 - pooled^2 * mean(c(1/2, 1/3)))
  expect_equal(a$between_well_sd, sqrt(a$between_well_variance_raw))
  expect_equal(a$interwell_limit, sqrt(2) * qnorm(.975) * inter)
  expect_equal(a$position_mean_sampling_limit, sqrt(2) * qnorm(.975) * pooled * sqrt(mean(c(1/2, 1/3))))
  expect_true(a$interwell_ratio > 1)
  expect_true(is.na(group_variability(x, times = 1L, na.rm = FALSE)$interwell_sd[1]))
  # A single read can estimate inter-well dispersion but not intra-well SD.
  g1 <- group_variability(x, times = 1L, positions = 1L)
  expect_true(all(is.na(g1$pooled_within_sd)))
  expect_true(all(is.finite(g1$interwell_sd)))
  # No positive log-only subset is silently substituted.
  x@data["A1", 1, 1, 1] <- -1
  nonpositive <- group_variability(x, times = 1L)
  expect_true(is.na(nonpositive$within_position_ratio[nonpositive$group == "A"]))
})

test_that("group summaries remain separate across physical plates", {
  x <- make_variability_experiment()
  y <- merge_experiments(first = x, second = x, axis = "sample")
  expect_equal(nrow(group_variability(y, times = 1L)), 4L)
  expect_equal(nrow(group_variability(y, times = 1L, by_plate = FALSE)), 2L)
  expect_true(all(group_variability(y, times = 1L, by_plate = FALSE)$n_wells == 4L))
})

test_that("the adjusted between-well component cannot become negative", {
  x <- make_variability_experiment()
  x@data["A1", 1, 1, ] <- c(1, 5, 9)
  x@data["A2", 1, 1, ] <- c(1, 5, 9)
  g <- group_variability(x, times = 1L)
  a <- g[g$group == "A", ]
  expect_true(a$between_well_variance_raw < 0)
  expect_equal(a$between_well_sd, 0)
})

test_that("repeatability uses paired well means and separates bias from dispersion", {
  x <- make_variability_experiment()
  r <- repeatability(x, by = "group")
  a <- r$summary[r$summary$group == "A", ]
  expect_equal(a$n_pairs, 2L)
  expect_equal(a$bias, 2)
  expect_equal(a$sd_difference, sqrt(2))
  expect_equal(a$within_acquisition_sd, 1)
  expect_equal(a$repeatability_coefficient, qnorm(.975) * sqrt(2))
  expect_equal(a$loa_lower, 2 - qnorm(.975) * sqrt(2))
  expect_equal(a$loa_upper, 2 + qnorm(.975) * sqrt(2))
  expect_true(a$rc_ci_lower < a$repeatability_coefficient)
  expect_true(a$rc_ci_upper > a$repeatability_coefficient)
  expect_equal(sort(r$pairs$difference), c(1, 1, 3, 3))
  log_r <- repeatability(x, scale = "log")
  expect_equal(log_r$summary$bias_ratio, exp(mean(log(r$pairs$ratio))))
  expect_equal(log_r$summary$repeatability_ratio, exp(log_r$summary$repeatability_coefficient))
  expect_error(repeatability(x, time_y = 1L), "distinct")
})

test_that("cross-file comparisons match by well, expose incomplete pairs and reject duplicates", {
  x <- make_variability_experiment()
  y <- subset(x, samples = c("A2", "A3", "A4"), times = 2L)
  y@sampleData$plate_id <- "P2"
  expect_warning(r <- repeatability(x, y, by = "group", match_by = "well"), "incomplete")
  expect_equal(sum(r$summary$n_pairs), 3L)
  expect_equal(r$pairs$status[r$pairs$well == "A1"], "unmatched_x")
  expect_error(repeatability(x, y, match_by = "well", na.rm = FALSE), "incomplete")
  y@sampleData$well[2] <- y@sampleData$well[1]
  expect_error(repeatability(x, y, match_by = "well"), "uniquely identify")
  x@data["A1", 1, 1, ] <- -1
  expect_error(repeatability(x, scale = "log"), "positive paired")
})

test_that("variability plot helpers produce buildable ggplots", {
  skip_if_not_installed("ggplot2")
  x <- make_variability_experiment()
  p <- plot_variability(x, plate_format = 24)
  expect_equal(nrow(p$data), 4L)
  expect_equal(nrow(p$layers[[1]]$data), 24L)
  expect_equal(p$data$.metric, p$data$cv)
  p2 <- plot_variability(x, metric = "condition_deviation", plate_format = 24)
  expect_equal(p2$data$.metric, c(-2.5, 2.5, -5, 5))
  p3 <- plot_well(x, "A1", times = 1)
  expect_equal(nrow(p3$data), 3L)
  expect_equal(p3$data$.grid_row, c(1L, 1L, 2L))
  p4 <- plot_variability_timeseries(x)
  expect_equal(nrow(p4$data), 8L)
  p5 <- plot_repeatability(repeatability(x, by = "group"))
  for (p in list(p, p2, p3, p4, p5)) expect_no_error(ggplot2::ggplot_build(p))
})

test_that("time series ribbon can use standard error across wells", {
  x <- make_variability_experiment()
  d <- PlateReaderExperiment:::.pre_timeseries_data(x, "group", NULL, TRUE, TRUE, "seconds", "sem")
  a <- d[d$.design_group == "A" & d$time_id == "T1", ]
  expect_equal(a$sem, a$sd / sqrt(a$n))
  expect_equal(a$ymin, a$value - a$sem)
  expect_equal(a$ymax, a$value + a$sem)
  skip_if_not_installed("ggplot2")
  p <- plot_timeseries(x, ribbon = "sem")
  expect_equal(p$data$ymin, d$ymin)
  expect_true(inherits(p$layers[[1]]$geom, "GeomRibbon"))
})
