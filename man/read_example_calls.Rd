\name{read_example_calls}
\alias{read_example_calls}
\title{Read Ten Example Syllables}
\description{Read a feature-only CSV with one real syllable from each source
species. The first row encountered for each species in the original CSV was
selected, then sorted by source species label. These examples exercise the
prediction API and do not constitute an independent evaluation set.}
\usage{read_example_calls()}
\value{A numeric data.frame with ten rows and 22 canonical MFCC predictor columns.
Source row numbers, RecordID values and reference species are listed in
\code{system.file("extdata", "example_key.csv", package = "anuraatlas")}.}
\examples{
calls <- read_example_calls()
dim(calls)
predict_species(calls[1:2, ])
}
\references{Colonna et al. (2015). Anuran Calls (MFCCs).
UCI Machine Learning Repository. \doi{10.24432/C5CC9H}.}
