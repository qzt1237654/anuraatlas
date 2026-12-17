
# Anura Atlas

Classify a frog-call syllable from its 22 normalized mel-frequency
cepstral coefficients (MFCCs). The R package and the Shiny app apply one
fixed ten-species classifier. Each result uses the species spelling in
the original release.

## Install and run a prediction

Install the package from its public repository. The command also installs its runtime dependencies.

``` r
install.packages("remotes")
remotes::install_github("qzt1237654/anuraatlas", dependencies = NA, upgrade = "never")
```

``` r
library(anuraatlas)
calls <- read_example_calls()
labels <- predict_species(calls)
data.frame(example = 1:3, predicted_species = labels[1:3])
```

    ##   example      predicted_species
    ## 1       1         AdenomeraAndre
    ## 2       2 AdenomeraHylaedactylus
    ## 3       3     Ameeregatrivittata

``` r
scores <- predict_scores(calls[1, , drop = FALSE])
head(sort(unlist(scores), decreasing = TRUE), 3)
```

    ##     AdenomeraAndre Ameeregatrivittata         HylaMinuta 
    ##        0.980682015        0.009665687        0.004608676

To score a CSV, preserve the input order and attach the returned labels
to the original rows:

``` r
input <- read.csv("my_calls.csv", check.names = FALSE)
input$predicted_species <- predict_species(input)
write.csv(input, "call_predictions.csv", row.names = FALSE)
```

## Input contract

Each row represents **one segmented syllable**. Supply numeric columns
`MFCCs_1` through `MFCCs_22` in any order. The source CSV’s first nine
headers include spaces, which the package accepts, as well as their
default base-R import equivalents. Predictors should follow the source
pipeline: 22 MFCCs derived using 44 triangular filters, divided by the
largest absolute coefficient in that syllable. Each row must have a maximum absolute value of 1. Label and recording
columns can stay in a CSV and are ignored during inference.

`predict_species()` returns one character label per row.
`predict_scores()` gives the ten softmax scores in the same order as the
input rows. The largest value is the model’s preferred label among these
ten classes. Scores have not been externally calibrated. Unseen species,
overlapping callers and arbitrary audio files fall outside the evaluated
use case.

Open `?predict_species` for argument validation, return types and
single-row examples. The ten bundled example rows are a convenience
sample. Their original row numbers, recording IDs and labels are in
`inst/extdata/example_key.csv`.

## Performance on unseen recordings

The archive contains 7,195 syllables from 60 recordings. Whole
recordings were assigned to development (45) or evaluation (15), with
all ten species represented in both. The same recording cannot
contribute syllables to both groups. The frozen classifier was evaluated
on 2,004 held-out syllables.

| Decision rule                 | Syllable accuracy | Macro recall | Macro F1 |
|:------------------------------|------------------:|-------------:|---------:|
| Training-set majority species |             0.481 |        0.100 |    0.065 |
| Nearest species centroid      |             0.721 |        0.632 |    0.486 |
| Gradient-boosted trees        |             0.748 |        0.700 |    0.521 |

Boosting achieved one-vs-rest macro AUROC 0.980 and macro average
precision 0.765. Its recording-cluster bootstrap interval for syllable
accuracy was wide (95%, 0.374–0.969). One test recording comprised 372
*AdenomeraAndre* syllables with zero correct species assignments.
Conversely, *Rhinellagranulosa* had only one reference syllable in the
holdout. These observations limit what the overall accuracy and
class-specific scores can establish about new individuals or sites. See
[class counts and scores](analysis/results/by_species.csv) and the
[recording assignments](analysis/results/recording_split.csv).

A second, nested recording-level analysis held out each of the 60
recordings once. Its pooled predictions gave 0.779 accuracy, 0.547 macro
F1 and 0.620 recall when averaging first across recordings within each
species and then across species. These figures describe a repeated
fitting procedure with inner tuning. The bundled classifier is the
frozen fit from the 45-record development set.

<figure>
<img src="man/figures/confusion.png"
alt="Confusion matrix of the ten source species on held-out recordings" />
<figcaption aria-hidden="true">Confusion matrix of the ten source
species on held-out recordings</figcaption>
</figure>

## Open the Shiny atlas

Open the [public Anura Atlas website](https://yihuixu24.shinyapps.io/Bio215_Frog_call_database/) or launch the same app from the installed package.

``` r
install.packages(c("shiny", "DT")) # Once per R installation
shiny::runApp(system.file("shiny", package = "anuraatlas"))
```

## Data and reproduction

The [Kaggle version 2
archive](https://www.kaggle.com/datasets/yasserhessein/anuran-calls-mfccs)
contains the same CSV as the [UCI
source](https://doi.org/10.24432/C5CC9H). Juan Colonna, Eduardo
Nakamura, Marco Cristo and Marcelo Gordo compiled the source dataset.
The supplied CSV and its example subsets are available under [CC BY
4.0](https://creativecommons.org/licenses/by/4.0/). The full citation,
checksum and transformation notes are in [the data attribution
file](inst/extdata/ATTRIBUTION.txt). Original software is released under
the MIT license.

From the repository root, install the analysis packages (`xgboost`,
`ggplot2`, `patchwork` and `ragg`). Run `Rscript analysis/train.R` for
training, fixed-holdout evaluation, permutation importance and TreeSHAP.
Run `Rscript analysis/nested-validation.R` for the separate grouped
sensitivity analysis. The saved booster and feature metadata are in
`inst/model/`. The evaluation output in `analysis/results/` includes the
fixed split, tuning scores, predictions and class-level results. Run
`Rscript tests/prediction.R` after installing the package to exercise
both entry points and input validation.
