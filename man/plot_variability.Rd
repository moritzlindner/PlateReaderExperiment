\name{plot_variability}
\alias{plot_variability}
\alias{plot_well}
\alias{plot_variability_timeseries}
\alias{plot_repeatability}
\title{Visualise plate-reader variability and agreement}
\usage{
plot_variability(x, metric = c("within_cv", "within_sd", "mean",
                 "condition_deviation", "condition_deviation_pct", "n_positions"),
                 by = "group", samples = NULL, channels = NULL, times = 1L,
                 positions = NULL, na.rm = TRUE, show_empty = TRUE,
                 plate_format = NULL, show_labels = TRUE, text_size = 3)

plot_well(x, wells = NULL, channels = NULL, times = 1L,
          positions = NULL, metric = c("value", "deviation", "deviation_pct"),
          show_labels = TRUE, text_size = 3)

plot_variability_timeseries(x, by = "group", by_plate = TRUE,
                            metric = c("cv", "sd", "difference_threshold"),
                            samples = NULL, channels = NULL, times = NULL,
                            positions = NULL, na.rm = TRUE, conf_level = .95,
                            time_unit = c("seconds", "minutes", "hours"))

plot_repeatability(result, label_wells = FALSE)
}
\arguments{
  \item{x}{A well-level \code{PlateReaderExperiment}.}
  \item{metric}{Quantity displayed. Plate maps: intra-well CV/SD, well mean, deviation from condition mean (absolute or percent) or number of positions. Well maps: individual signal or deviation from well mean (absolute or percent). Time series: CV, SD, or the corresponding absolute difference limits.}
  \item{by}{Condition/design metadata columns. On plate maps, used for deviation calculations only; NULL pools conditions.}
  \item{samples,channels,times,positions}{Optional dimension selectors. Plate and well maps default to the first time point, while time series defaults to all.}
  \item{na.rm}{Ignore missing and non-finite readings.}
  \item{show_empty}{Show the full inferred or supplied plate format, including unmeasured wells.}
  \item{plate_format}{One of 6, 12, 24, 48, 96, 384, 1536; NULL infers the smallest containing plate grid.}
  \item{show_labels}{Print metric values, and physical well IDs on plate maps.}
  \item{text_size}{Size of the text labels.}
  \item{wells}{Physical well or sample identifiers. NULL displays the first sample. A well ID may select multiple plates; samples remain separate.}
  \item{by_plate}{Calculate and plot plate-specific condition summaries (default).}
  \item{conf_level}{Probability for difference thresholds.}
  \item{time_unit}{Time axis units.}
  \item{result}{Output of \code{repeatability()}.}
  \item{label_wells}{Label Bland-Altman points with first-acquisition sample identifiers.}
}
\description{
Plate heatmaps preserve the physical well arrangement, facet plates, channels
and time points, and distinguish unmeasured from unavailable metric values.
Spatial read maps use the within-well grid coordinates. Time-series plots
compare intra-well and inter-well variability. Bland-Altman plots show the
paired bias and limits of agreement separately by channel and condition.
}
\details{
Condition deviation maps compare each well mean to its same-condition,
same-plate mean (including the well itself). No deviation is computed when
fewer than two wells contribute. Percent deviation requires a positive
reference mean. These maps are exploratory quality-control views, not
independent outlier tests. When coordinates are not stored, standard well
labels and position IDs such as \code{"1;2"} are used to reconstruct them.

Time-series plots plot the pooled intra-well and observed inter-well
statistics separately. They do not pool individual positions as independent
wells. Bland-Altman plots use the raw or log analysis scale specified in
\code{repeatability()}.
}
\value{A \code{ggplot} object. Requires the suggested package \pkg{ggplot2}.}
\examples{
\dontrun{
plot_variability(x, metric = "within_cv", plate_format = 24)
plot_variability(x, metric = "condition_deviation_pct", by = "group")
plot_well(x, wells = "A1", channels = "GFP")
plot_variability_timeseries(x, by = "group", metric = "cv", time_unit = "hours")
plot_repeatability(repeatability(x, time_x = 1, time_y = 2))
}
}
\seealso{\code{\link{well_variability}}, \code{\link{group_variability}}, \code{\link{repeatability}}}
