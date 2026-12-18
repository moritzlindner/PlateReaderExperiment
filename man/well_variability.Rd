\name{well_variability}
\alias{well_variability}
\title{Summarise the individual within-well position measurements}
\usage{
well_variability(x, samples = NULL, channels = NULL, times = NULL,
                 positions = NULL, na.rm = TRUE)
}
\arguments{
  \item{x}{A well-level \code{PlateReaderExperiment}, before averaging by group.}
  \item{samples,channels,times,positions}{Optional dimension identifiers, indices or logical selectors.}
  \item{na.rm}{If TRUE, ignore missing and non-finite position readings. If FALSE, return missing summaries for wells with any unavailable selected position.}
}
\description{
Computes one row per sample/well, channel and logical time, using the
individual readings rather than the instrument-reported mean or SD.
}
\details{
The result includes \code{n_positions_total} (the number of selected
position IDs in the assay dimension), \code{n_positions} (the number of finite
readings), \code{n_nonpositive}, \code{mean}, sample \code{sd}, and \code{cv}
(100 times SD divided by the positive arithmetic mean). The SD and CV are
missing when fewer than two positions are available; CV is undefined for
nonpositive means and unstable near zero. \code{log_mean} and \code{log_sd}
summarise natural-log readings only when every usable reading is positive.

Sample, plate, design and time descriptors are attached by identifier. The
number of selected positions can include grid positions that were not
measured in a particular channel. A single-position or position-averaged
object cannot estimate spatial dispersion. Spatial heterogeneity within a
well is not necessarily technical instrument error.
}
\value{A data frame.}
\examples{
\dontrun{
well_variability(x, channels = "GFP", times = 1)
}
}
\seealso{\code{\link{group_variability}}, \code{\link{plot_variability}}, \code{\link{plot_well}}}
