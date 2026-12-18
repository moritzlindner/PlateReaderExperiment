make_kinetic <- function() {
  f <- system.file("extdata", "tecan_kinetic_multiread.xlsx", package = "PlateReaderExperiment")
  suppressWarnings(read.tecan(f, tz = "Europe/Berlin", invalid_value_handling = "drop_by_timepoint"))
}

test_that("position averaging keeps a length-one fourth dimension", {
  x <- make_kinetic()
  y <- average_positions(x)
  expect_equal(dim(y), c(24, 2, 2, 1))
  expect_equal(positionData(y)$position_id, "mean")
  expect_equal(assay(y)["A1", "eGFP-Peak-Peak", "T001", "mean"], 20549.25)
})

test_that("design, grouping, control subtraction and subsetting work", {
  x <- make_kinetic()
  d <- data.frame(
    well = sampleData(x)$well,
    group = rep(c("control", "treated"), each = 12),
    biological_sample = paste0("sample_", seq_len(24)),
    stringsAsFactors = FALSE
  )
  x <- set_design(x, d, by = "well")
  expect_equal(design(x)$group[1], "control")

  xs <- subset(x, group = "treated", channels = "eGFP-Peak-Peak")
  expect_equal(dim(xs)[1:2], c(12, 1))

  xc <- subtract_control(x, control = "control")
  vals <- assay(xc)[design(xc)$group == "control", "eGFP-Peak-Peak", "T001", "1;2"]
  expect_equal(mean(vals, na.rm = TRUE), 0, tolerance = 1e-10)

  xg <- average_by_group(x, by = "group")
  expect_equal(dim(xg), c(2, 2, 2, 12))
  expect_equal(design(xg)$group, c("control", "treated"))
})

test_that("long data frame contains descriptors and design", {
  x <- make_kinetic()
  d <- data.frame(well = sampleData(x)$well,
                  group = rep(c("control", "treated"), each = 12),
                  stringsAsFactors = FALSE)
  x <- set_design(x, d, by = "well")
  df <- as.data.frame(x)
  expect_equal(nrow(df), prod(dim(x)))
  expect_true(all(c("sample_id", "well", "group", "channel_id", "time_id",
                    "position_id", "value", "grid_row", "grid_column") %in% names(df)))
})

test_that("plot helpers return ggplot objects", {
  skip_if_not_installed("ggplot2")
  x <- make_kinetic()
  d <- data.frame(well = sampleData(x)$well,
                  group = rep(c("control", "treated"), each = 12),
                  biological_sample = paste0("sample_", seq_len(24)),
                  stringsAsFactors = FALSE)
  x <- set_design(x, d, by = "well")
  p1 <- plot_violin(x, group_by = "group", channels = "eGFP-Peak-Peak",
                    times = "T001", colour_by = "biological_sample",
                    show_positions = TRUE)
  p2 <- plot_timeseries(x, by = "group", channels = "eGFP-Peak-Peak")
  p3 <- plot_boxplot(x, group_by = "group", channels = "eGFP-Peak-Peak",
                     times = "T001", colour_by = "biological_sample",
                     show_positions = TRUE)
  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
  expect_s3_class(p3, "ggplot")
  expect_equal(nrow(p3$layers[[1]]$data), 24L)
  expect_equal(nrow(p3$layers[[2]]$data), 24L * 12L)
})


test_that("time series show sample SD ribbons and accurate contributing-well counts", {
  skip_if_not_installed("ggplot2")
  a <- array(NA_real_, dim = c(3, 1, 2, 2),
             dimnames = list(sample = c("A1", "A2", "A3"), channel = "GFP",
                             time = c("T001", "T002"), position = c("P1", "P2")))
  a[, 1, 1, 1] <- c(1, 3, 10)
  a[, 1, 1, 2] <- c(3, 5, 12)
  a[, 1, 2, 1] <- c(2, NA, 11)
  a[, 1, 2, 2] <- c(4, NA, 13)
  x <- PlateReaderExperiment(a, design = data.frame(
    sample_id = c("A1", "A2", "A3"), group = c("treated", "treated", "control")
  ))
  p <- plot_timeseries(x)
  expect_true(inherits(p$layers[[1]]$geom, "GeomRibbon"))
  d <- p$data[p$data$.design_group == "treated" & p$data$time_id == "T001", ]
  expect_equal(d$n, 2L)
  expect_equal(d$value, 3)
  expect_equal(d$sd, sqrt(2))
  expect_equal(d$ymin, 3 - sqrt(2))
  expect_equal(d$ymax, 3 + sqrt(2))
  expect_true(all(is.na(p$data$sd[p$data$n == 1L])))
  expect_setequal(levels(p$data$.plot_colour), c("treated (n=1-2)", "control (n=1)"))
  expect_no_error(ggplot2::ggplot_build(p))

  p_no <- plot_timeseries(x, show_ribbon = FALSE)
  expect_false(any(vapply(p_no$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1L))))
  expect_equal(p_no$data$value, p$data$value)
  p_ind <- plot_timeseries(x, group_average = FALSE)
  expect_false(any(vapply(p_ind$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1L))))
  expect_equal(length(unique(p_ind$data$.plot_group)), 3L)

  p_pos <- plot_timeseries(x, position_average = FALSE)
  expect_equal(length(unique(p_pos$data$.plot_group)), 4L)
  d <- p_pos$data[p_pos$data$.design_group == "treated" & p_pos$data$time_id == "T001", ]
  expect_equal(sort(d$value), c(2, 4))
  expect_true(all(d$n == 2L))
})
