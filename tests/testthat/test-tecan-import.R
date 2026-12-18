test_that("plate-matrix Tecan exports normalize to 4-D", {
  f <- system.file("extdata", "tecan_plate_matrix_1.xlsx", package = "PlateReaderExperiment")
  x <- read.tecan(f, tz = "Europe/Berlin")
  expect_s4_class(x, "PlateReaderExperiment")
  expect_equal(dim(x), c(36, 8, 1, 1))
  expect_equal(positionData(x)$position_id, "P001")
  expect_equal(assay(x)["A1", "CFP", "T001", "P001"], 3170)
  expect_equal(metadata(x)$source_format, "plate_matrix")
})

test_that("a folder of plate matrices becomes the time dimension", {
  td <- tempfile(); dir.create(td)
  f1 <- system.file("extdata", "tecan_plate_matrix_1.xlsx", package = "PlateReaderExperiment")
  f2 <- system.file("extdata", "tecan_plate_matrix_2.xlsx", package = "PlateReaderExperiment")
  file.copy(c(f1, f2), td)
  x <- read.tecan(td, tz = "Europe/Berlin")
  expect_equal(dim(x), c(36, 8, 2, 1))
  expect_equal(nrow(timeData(x)), 2)
  expect_equal(nrow(acquisitionData(x)), 36 * 8 * 2)
})

test_that("kinetic imports require a policy for explicit INVALID means", {
  f <- system.file("extdata", "tecan_kinetic_multiread.xlsx", package = "PlateReaderExperiment")
  expect_error(read.tecan(f, tz = "Europe/Berlin"),
               "Invalid Tecan measurement values:.*T003.*invalid_value_handling")
  expect_warning(
    x <- read.tecan(f, tz = "Europe/Berlin", invalid_value_handling = "drop_by_timepoint"),
    "drop_by_timepoint removed"
  )
  expect_equal(dim(x), c(24, 2, 2, 12))
  expect_equal(channelData(x)$channel_id, c("eGFP-Peak-Peak", "eGFP-Peak-Trough"))
  expect_equal(timeData(x)$cycle, 1:2)
  expect_equal(nrow(positionData(x)), 12)
  expect_equal(assay(x)["A1", "eGFP-Peak-Peak", "T001", "1;2"], 20708)
  expect_equal(metadata(x)$kinetic$requested_cycles, 4)
  expect_equal(metadata(x)$kinetic$unobserved_requested_cycles, 4)
  expect_equal(metadata(x)$invalid_value_exclusions$time_ids, "T003")
  expect_true(all(metadata(x)$invalid_measurements$time_id == "T003"))
  expect_true(all(metadata(x)$invalid_measurements$flag == "INVALID"))
  expect_true(validObject(x))

  expect_warning(
    y <- read.tecan(f, tz = "Europe/Berlin", invalid_value_handling = "drop_by_channel"),
    "drop_by_channel removed"
  )
  expect_identical(sampleData(y)$sample_id, "A1")
  expect_equal(dim(y), c(1, 2, 3, 12))
  # Ordinary absent readings remain NA; explicit flags, not blank cells,
  # determine which wells are excluded.
  expect_true(is.na(assay(y)["A1", "eGFP-Peak-Peak", "T003", "2;3"]))
  expect_true(validObject(y))
})

test_that("single-time multi-read Tecan exports retain within-well positions", {
  f <- system.file("extdata", "tecan_single_time_multiread.xlsx", package = "PlateReaderExperiment")
  x <- read.tecan(f, tz = "Europe/Berlin")
  expect_s4_class(x, "PlateReaderExperiment")
  expect_equal(dim(x), c(24, 4, 1, 12))
  expect_equal(channelData(x)$channel_id,
               c("eGFP-Peak-Peak", "miRFP", "mCherry", "LSS-Mkate"))
  expect_equal(timeData(x)$time_id, "T001")
  expect_equal(nrow(positionData(x)), 12)
  expect_equal(assay(x)["A1", "eGFP-Peak-Peak", "T001", "1;2"], 13939)
  expect_equal(assay(x)["D6", "LSS-Mkate", "T001", "4;3"], 13748)
  expect_equal(metadata(x)$source_format, "single_time_multi_read")
  expect_equal(nrow(acquisitionData(x)), 24 * 4)
  expect_true(all(acquisitionData(x)$n_positions_observed == 12))
})

test_that("a folder of single-time multi-read exports becomes the time dimension", {
  td <- tempfile(); dir.create(td)
  f <- system.file("extdata", "tecan_single_time_multiread.xlsx", package = "PlateReaderExperiment")
  file.copy(f, file.path(td, "read_1.xlsx"))
  file.copy(f, file.path(td, "read_2.xlsx"))
  x <- read.tecan(td, tz = "Europe/Berlin", order_by = "file")
  expect_equal(dim(x), c(24, 4, 2, 12))
  expect_equal(nrow(timeData(x)), 2)
  expect_equal(nrow(acquisitionData(x)), 24 * 4 * 2)
})


test_that("SparkControl OVER and INVALID cells become NA with warnings", {
  expect_warning(
    over <- PlateReaderExperiment:::.tecan_cell_number(
      "OVER", "example.xlsx", 67L, "measurement at 2;4", TRUE
    ),
    "converted to NA"
  )
  expect_true(is.na(over))

  expect_warning(
    invalid <- PlateReaderExperiment:::.tecan_cell_number(
      "INVALID", "example.xlsx", 68L, "measurement at 2;5", TRUE
    ),
    "converted to NA"
  )
  expect_true(is.na(invalid))
})


# Re-export a modified worksheet as a standard xlsx, using the same input parser
# as production to handle SparkControl's optional malformed-archive repair.
write_tecan_fixture <- function(m, path) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Result sheet")
  openxlsx::writeData(wb, 1, m, colNames = FALSE, rowNames = FALSE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

test_that("OVER in plate-matrix folders drops whole wells or time points", {
  f <- system.file("extdata", "tecan_plate_matrix_1.xlsx", package = "PlateReaderExperiment")
  td <- tempfile(); dir.create(td)
  file.copy(f, file.path(td, "01.xlsx"))
  m <- PlateReaderExperiment:::.tecan_read_matrix(f)
  header <- which(m[, 1L] == "<>")[1L]
  m[header + 1L, 2L] <- "OVER"
  write_tecan_fixture(m, file.path(td, "02.xlsx"))
  write_tecan_fixture(m, file.path(td, "03.xlsx"))
  expect_error(read.tecan(td, order_by = "file", tz = "Europe/Berlin"),
               "CFP at T002-T003.*A1.*OVER.*invalid_value_handling")
  expect_warning(x <- read.tecan(td, order_by = "file", tz = "Europe/Berlin",
                               invalid_value_handling = "drop_by_channel"),
                 "drop_by_channel removed 1 well")
  expect_equal(dim(x), c(35, 8, 3, 1))
  expect_false("A1" %in% sampleData(x)$sample_id)
  expect_true(all(acquisitionData(x)$sample_id != "A1"))
  expect_equal(metadata(x)$invalid_value_exclusions$sample_ids, "A1")
  expect_equal(metadata(x)$invalid_measurements$time_id, c("T002", "T003"))
  expect_true(validObject(x))
  expect_warning(y <- read.tecan(td, order_by = "file", tz = "Europe/Berlin",
                               invalid_value_handling = "drop_by_timepoint"),
                 "drop_by_timepoint removed")
  expect_equal(dim(y), c(36, 8, 1, 1))
  expect_equal(timeData(y)$time_id, "T001")
  expect_true(all(acquisitionData(y)$time_id == "T001"))
  expect_equal(assay(y)["A1", "CFP", "T001", "P001"], 3170)
  expect_equal(metadata(y)$invalid_value_exclusions$time_ids, c("T002", "T003"))
  expect_true(validObject(y))
  expect_error(read.tecan(file.path(td, "02.xlsx"), tz = "Europe/Berlin",
                          invalid_value_handling = "drop_by_timepoint"),
               "would remove every time point")
})

test_that("single-time multi-read imports detect raw flags and INVALID means independently", {
  f <- system.file("extdata", "tecan_single_time_multiread.xlsx", package = "PlateReaderExperiment")
  m <- PlateReaderExperiment:::.tecan_read_matrix(f)
  header <- which(m[, 1L] == "Well")[1L]
  mean_row <- which(m[, 1L] == "Mean" & seq_len(nrow(m)) > header)[1L]
  pos_row <- which(m[, 1L] == "1;2" & seq_len(nrow(m)) > header)[1L]
  m[pos_row, 2L] <- "OVER"
  # A2 has all valid positions but an INVALID instrument-reported mean.
  m[mean_row, 3L] <- "INVALID"
  path <- tempfile(fileext = ".xlsx")
  write_tecan_fixture(m, path)
  expect_error(read.tecan(path, tz = "Europe/Berlin"),
               "eGFP-Peak-Peak at T001.*A2.*A1.*invalid_value_handling")
  expect_warning(x <- read.tecan(path, tz = "Europe/Berlin",
                               invalid_value_handling = "drop_by_channel"),
                 "drop_by_channel removed 2 well")
  expect_equal(dim(x), c(22, 4, 1, 12))
  expect_false(any(c("A1", "A2") %in% sampleData(x)$sample_id))
  flags <- metadata(x)$invalid_measurements
  expect_equal(flags$flag, c("INVALID", "OVER"))
  expect_equal(flags$field, c("Mean", "1;2"))
  expect_true(validObject(x))
})

test_that("a blank cell is not treated as an explicit instrument flag", {
  f <- system.file("extdata", "tecan_plate_matrix_1.xlsx", package = "PlateReaderExperiment")
  m <- PlateReaderExperiment:::.tecan_read_matrix(f)
  header <- which(m[, 1L] == "<>")[1L]
  m[header + 1L, 2L] <- ""
  path <- tempfile(fileext = ".xlsx")
  write_tecan_fixture(m, path)
  x <- read.tecan(path, tz = "Europe/Berlin")
  expect_equal(dim(x), c(36, 8, 1, 1))
  expect_true(is.na(assay(x)["A1", "CFP", "T001", "P001"]))
  expect_null(metadata(x)$invalid_measurements)
})

test_that("a kinetic raw OVER is handled even if the reported mean is numeric", {
  f <- system.file("extdata", "tecan_kinetic_multiread.xlsx", package = "PlateReaderExperiment")
  m <- PlateReaderExperiment:::.tecan_read_matrix(f)
  pos_row <- which(m[, 1L] == "1;2")[1L]
  m[pos_row, 2L] <- "OVER"
  path <- tempfile(fileext = ".xlsx")
  write_tecan_fixture(m, path)
  expect_error(read.tecan(path, tz = "Europe/Berlin"),
               "eGFP-Peak-Peak at T001, T003")
  expect_warning(x <- read.tecan(path, tz = "Europe/Berlin",
                               invalid_value_handling = "drop_by_timepoint"),
                 "drop_by_timepoint removed")
  expect_equal(timeData(x)$time_id, "T002")
  expect_equal(metadata(x)$invalid_value_exclusions$time_ids, c("T001", "T003"))
  expect_true("OVER" %in% metadata(x)$invalid_measurements$flag)
  expect_error(read.tecan(path, tz = "Europe/Berlin",
                          invalid_value_handling = "drop_by_channel"),
               "would remove every well")
})
