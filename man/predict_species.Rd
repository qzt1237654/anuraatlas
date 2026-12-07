\name{predict_species}
\alias{predict_species}
\alias{predict_scores}
\title{Identify Species from Syllable Coefficients}
\description{Apply the bundled multiclass gradient-boosted tree classifier to
segmented frog-call syllables. The fitted model and feature construction are
shared with the Anura Atlas Shiny application.}
\usage{
predict_species(newdata)

predict_scores(newdata)
}
\arguments{
  \item{newdata}{A nonempty data.frame with one row per segmented syllable.
  Supply the 22 finite numeric predictors named by \code{predictor_columns()},
  normalized by the maximum absolute coefficient within the syllable. The
  original CSV headers (including spaces) and their base-R import equivalents
  are accepted. Coefficients must lie between -1 and 1. Extra columns,
   including known species, are ignored. Column order is unrestricted.
   The maximum absolute value in each row must be within 1e-6 of one.}
}
\details{The input should match the original 44-filter MFCC extraction
protocol. A coefficient describes the shape of the spectral envelope, with no
direct mapping from coefficient number to acoustic frequency. Unknown species
and raw audio are outside the scope of the classifier. Scores are the
multiclass softmax outputs of a closed-set model. They have not been calibrated
against independent field data. The first maximum in the fitted class order
resolves exact ties. Missing values and duplicate predictor names raise errors.}
\value{\code{predict_species()} returns a character vector, one source species
label per input row, in input order. \code{predict_scores()} returns a
data.frame of the same row count with one numeric column per source species.
Each row sums to one up to floating-point tolerance.}
\examples{
calls <- read_example_calls()
labels <- predict_species(calls)
head(labels)
scores <- predict_scores(calls[1, , drop = FALSE])
sort(unlist(scores, use.names = TRUE), decreasing = TRUE)[1:3]
}
\seealso{\code{\link{predictor_columns}}, \code{\link{read_example_calls}}}
\references{Colonna, J., Nakamura, E., Cristo, M., and Gordo, M. (2015).
Anuran Calls (MFCCs). UCI Machine Learning Repository. \doi{10.24432/C5CC9H}.}
