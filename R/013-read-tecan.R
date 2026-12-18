#' Read Tecan SparkControl Excel results
#'
#' Automatically detects the supported SparkControl export layout and converts
#' all supported formats to one PlateReaderExperiment representation. A folder
#' of single-time plate-matrix or multi-position exports is interpreted as a time
#' series; a kinetic multi-read export contains its time points in one workbook.
#' Interrupted single-time multi-read exports are imported best-effort: observed
#' values are retained and missing measurements or timestamps are stored as `NA`.
#'
#' @param path Excel workbook or folder containing workbooks.
#' @param sheet Expected result worksheet name. If a workbook has exactly one
#'   worksheet, that worksheet is accepted automatically.
#' @param pattern File-selection regular expression when path is a folder.
#' @param recursive Search subdirectories.
#' @param order_by For folders of single-time exports, order time points by
#'   start time or file name.
#' @param tz Time zone for timestamps lacking an explicit zone.
#' @param invalid_value_handling Handling of explicit instrument flags (OVER or
#'   INVALID in individual readings, Mean or StDev). By default, stop and
#'   report affected channels, time points and wells. "drop_by_channel" removes
#'   every affected well from all channels and time points;
#'   "drop_by_timepoint" removes every affected time point for all wells and
#'   channels. Blank cells remain NA. Exclusions and original flags are
#'   recorded in metadata.
#' @return PlateReaderExperiment.
#' @export
read.tecan <- function(
    path,
    sheet = "Result sheet",
    pattern = "\\.(xlsx|xlsm)$",
    recursive = FALSE,
    order_by = c("start_time", "file"),
    tz = Sys.timezone(),
    invalid_value_handling = c("error", "drop_by_channel", "drop_by_timepoint")) {

  invalid_value_handling <- match.arg(invalid_value_handling)
  invalid <- new.env(parent = emptyenv())
  invalid$records <- list()
  finish <- function(x) .tecan_handle_invalid(x, invalid, invalid_value_handling)
  order_by <- match.arg(order_by)
  if (is.na(tz) || !nzchar(tz)) tz <- "UTC"

  if (dir.exists(path)) {
    files <- list.files(path, pattern = pattern, full.names = TRUE,
                        recursive = recursive, ignore.case = TRUE)
    files <- files[!grepl("^~\\$", basename(files))]
    files <- sort(files, method = "radix")
    if (!length(files)) .pre_abort("No Tecan Excel workbooks found in '%s'.", path)
    formats <- vapply(files, .tecan_detect_format, character(1L), sheet = sheet)

    if (length(unique(formats)) != 1L) {
      .pre_abort("Folder contains mixed Tecan export formats: %s",
                 paste(sprintf("%s=%s", basename(files), formats), collapse = "; "))
    }
    if (formats[[1L]] == "plate_matrix") {
      return(finish(.tecan_build_plate_experiment(files, sheet, tz, order_by, invalid)))
    }
    if (formats[[1L]] == "single_time_multi_read") {
      return(finish(.tecan_build_single_multiread_experiment(files, sheet, tz, order_by, invalid)))
    }
    if (length(files) != 1L) {
      .pre_abort(paste0(
        "A folder with multiple kinetic multi-read workbooks is ambiguous: files could be ",
        "replicate plates rather than consecutive time points. Read each workbook separately."
      ))
    }
    return(finish(.tecan_build_kinetic_experiment(files[[1L]], sheet, tz, invalid)))
  }

  if (!file.exists(path)) .pre_abort("Path does not exist: %s", path)
  format <- .tecan_detect_format(path, sheet)
  if (format == "plate_matrix") {
    finish(.tecan_build_plate_experiment(path, sheet, tz, order_by, invalid))
  } else if (format == "single_time_multi_read") {
    finish(.tecan_build_single_multiread_experiment(path, sheet, tz, order_by, invalid))
  } else if (format == "kinetic_multi_read") {
    finish(.tecan_build_kinetic_experiment(path, sheet, tz, invalid))
  } else {
    .pre_abort("Unsupported Tecan format '%s'.", format)
  }
}
