\name{repeatability}
\alias{repeatability}
\title{Paired well-mean test-retest repeatability and agreement}
\usage{
repeatability(x, y = NULL, time_x = 1L, time_y = NULL,
              channels = NULL, positions = NULL, by = NULL,
              match_by = NULL, scale = c("raw", "log"),
              na.rm = TRUE, conf_level = 0.95)
}
\arguments{
  \item{x}{First well-level \code{PlateReaderExperiment}.}
  \item{y}{Second experiment, or NULL to compare two distinct time points within x.}
  \item{time_x,time_y}{Exactly one time point ID or index in each acquisition. Default: first in x, second within x or first in separate y.}
  \item{channels,positions}{Optional channel and position selectors.}
  \item{by}{Optional condition or metadata columns for stratified summaries; matched wells must agree on these values.}
  \item{match_by}{Well-identifying columns in addition to channel ID. Defaults to sample ID within one object, plate ID and well across separate objects when available, otherwise sample ID. Choose \code{"well"} explicitly for corresponding wells on differently labelled plates. Matching keys must be unique.}
  \item{scale}{\code{"raw"} for absolute differences, or \code{"log"} for natural log ratios of strictly positive arithmetic well means.}
  \item{na.rm}{If TRUE, retain incomplete/unmatched pairs in the pair table, but warn and exclude them from estimates. If FALSE, reject incomplete pairs.}
  \item{conf_level}{Probability for normal-approximation limits and confidence intervals.}
}
\description{
Pairs unweighted within-well arithmetic means by physical or sample
identifiers and channel, without using the instrument-reported means.
}
\details{
The paired difference is y minus x (log y minus log x for log-scale analysis).
The mean difference is relative bias; the SD of paired differences measures
dispersion. Under equal independent acquisition errors, the implied
within-acquisition SD is the difference SD divided by the square root of two.
The repeatability coefficient is the normal quantile times the difference SD;
limits of agreement are bias plus or minus this coefficient. Because bias
may be nonzero, the coefficient is a half-width, not a symmetric threshold
around zero for uncorrected differences. The bias and repeatability coefficient
confidence intervals use Student t and chi-squared distributions respectively
and assume independent normally distributed paired differences.

On the log scale, the additional exponentiated quantities are geometric
bias ratio, multiplicative repeatability factor, and ratio limits of agreement.
Nonpositive paired means are rejected rather than silently omitted.

Results require stable samples, equivalent acquisition conditions, and
independent paired units for a repeatability interpretation. When the signal
could change biologically over time or the instrument settings differ,
these are descriptive agreement estimates, not pure instrument error.
Multiple repeated time points require explicit pair selections rather than
treating all dependent differences as independent.
}
\value{A list of class \code{PlateReaderRepeatability}: \code{summary} (per channel and selected condition), \code{pairs} (matched and unmatched well means, counts, status and differences), and \code{settings}.}
\references{
Bland JM, Altman DG. Measuring agreement in method comparison studies.
Stat Methods Med Res 1999;8:135--160. doi:10.1177/096228029900800204.
}
\examples{
\dontrun{
r <- repeatability(x, time_x = 1, time_y = 2, by = "group")
r$summary
plot_repeatability(r)
r2 <- repeatability(first, second, match_by = "well", scale = "log")
}
}
\seealso{\code{\link{plot_repeatability}}, \code{\link{group_variability}}}
