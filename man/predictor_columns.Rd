\name{predictor_columns}
\alias{predictor_columns}
\title{List the Ordered Acoustic Predictors}
\description{Return the canonical names for the 22 normalized mel-frequency
cepstral coefficients expected by the classifier.}
\usage{predictor_columns()}
\value{A character vector in coefficient order from \code{MFCCs_1} to
\code{MFCCs_22}.}
\examples{
predictor_columns()
identical(names(read_example_calls()), predictor_columns())
}
