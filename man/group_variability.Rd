\name{group_variability}
\alias{group_variability}
\title{Estimate intra-well and inter-well variability by condition}
\usage{
group_variability(x, by = "group", by_plate = TRUE,
                  samples = NULL, channels = NULL, times = NULL,
                  positions = NULL, na.rm = TRUE, conf_level = 0.95)
}
\arguments{
  \item{x}{A well-level \code{PlateReaderExperiment}.}
  \item{by}{Character vector of condition/design or sample metadata columns; NULL means pool conditions.}
  \item{by_plate}{Keep each physical plate separate (default TRUE). FALSE pools wells across plates and may confound inter-plate and within-plate variability.}
  \item{samples,channels,times,positions}{Optional dimension selectors.}
  \item{na.rm}{Ignore missing and non-finite readings (default TRUE). FALSE makes summaries missing when any included well summary is unavailable.}
  \item{conf_level}{Probability for normal-approximation difference limits, between 0 and 1.}
}
\description{
Calculates pooled intra-well and observed inter-well variability within each
condition, channel, time and (by default) plate. Wells, not positions, are
the replicate units for inter-well summaries.
}
\details{
The result contains the total and contributing well counts, number and range
of contributing positions, and the pooled within-well residual degrees of
freedom. \code{mean} is the unweighted mean of the available well means.
\code{pooled_within_sd} pools the within-well sample variances weighted by
their residual degrees of freedom. \code{interwell_sd} is the sample SD
of the well means. Their corresponding CVs divide by the positive grand
mean and multiply by 100. CV is unstable close to zero.

Under independent, homogeneous position errors and independent replicate
wells, an estimate of the variance attributable to differences between wells
is the observed variance of the well means minus the pooled position
variance times the average inverse number of positions per well. This
method-of-moments estimate handles unequal numbers of positions.
\code{between_well_variance_raw} retains negative estimates;
\code{between_well_sd} uses the nonnegative estimate, and
\code{between_well_cv} expresses it relative to the grand mean.
A zero corrected component is not proof of no between-well variation.

\code{within_position_limit} and \code{interwell_limit} are the pooled
position SD and observed well-mean SD, respectively, multiplied by
\eqn{z \sqrt{2}} (approximately 2.77 for 95 percent). They describe expected
absolute differences between independent comparable positions or between
two comparable wells, assuming a common normal error distribution.
\code{position_mean_sampling_limit} gives the model-based position-sampling
contribution for two means, using the average inverse observed position count.
It does not estimate the error of rereading the same physical well.

A parallel calculation on natural-log position measurements is provided
when all included readings are positive: \code{log_geometric_mean},
\code{pooled_within_log_sd}, \code{interwell_log_sd},
\code{between_well_log_sd}, and the multiplicative upper factors
\code{within_position_ratio}, \code{position_mean_sampling_ratio},
\code{interwell_ratio}. Their lower factors are reciprocals. The log-scale
well means are geometric means of positions, not arithmetic well means.

Estimates requiring replicate wells or positions are missing when too few
are available. Spatial heterogeneity, cell distribution, biological variation,
and correlation between positions can violate the error model. These
difference limits are descriptive, not hypothesis tests of treatment effects.
Use paired, stable acquisitions for actual test-retest repeatability.
}
\value{A data frame per condition, plate (by default), channel and time point.}
\references{
Bland JM, Altman DG. Measurement error. BMJ 1996;312:1654.
doi:10.1136/bmj.312.7047.1654.
}
\examples{
\dontrun{
g <- group_variability(x, by = "group")
g[, c("group", "channel_id", "n_wells", "pooled_within_cv", "interwell_cv", "interwell_limit")]
}
}
\seealso{\code{\link{well_variability}}, \code{\link{repeatability}}, \code{\link{plot_variability_timeseries}}}
