# Reproducing the recording-held-out experiment

From the repository root, run `Rscript analysis/train.R`. The script reads the complete CSV in `inst/extdata/`, tunes and fits the model, writes the portable XGBoost booster and metadata to `inst/model/`, then rebuilds its evaluation and figures. It checks that IDs are disjoint, all training folds contain every class, the serialized booster reproduces the in-memory predictions, and the TreeSHAP contributions reconstruct all test margins. Training used R 4.6.0, xgboost 3.2.1.1, ggplot2 4.0.3, patchwork 1.3.2 and ragg 1.5.2. The full environment is in [sessionInfo.txt](results/sessionInfo.txt).

## Cohort, split and estimand

The target is the CSV's species label for one segmented syllable from a previously unseen recording of one of ten known species. The source associates one specimen with each recording. The 7,195 rows represent 60 recording IDs. Taxonomy, row order and ID are excluded from the model. The 22 inputs are the normalized MFCCs supplied in the source. To preserve data provenance, the original CSV headers and taxon labels remain unchanged in the database. The interface accepts canonical coefficient names.

With seed 215, shuffle recordings within each species. Hold out the greater of one ID or the rounded 25% of that species' IDs. This yields 15 test recordings (2,004 syllables) and 45 development recordings (5,191 syllables). All ten species occur on both sides. In development, randomly rotate fold assignments within species across three grouped folds. Each validation fold is disjoint from its corresponding training fold. The [split manifest](results/recording_split.csv) records all assignments and sizes. Fold zero denotes the holdout in this dataset.

The combined development criterion first averages correctness across syllables within each recording, then across recordings within each species, then across species. A 400-syllable recording and a four-syllable recording of the same species have equal weight under that criterion. Headline test accuracy instead weights every syllable equally. Each estimator answers a different sampling question.

## Fitting and comparison

Twenty-two signed coefficients form the raw feature set. As a candidate representation, append root-mean-square values across C02–C06, C07–C13 and C14–C22. These summarize coefficient magnitude by cepstral order. The summaries cannot be read as energy in physical frequency bands. They are deterministic functions of a single input row.

For each of eight candidates, combine depths 2/4, 60/120 boosting rounds and raw/augmented features. Use all training rows and columns at each round, histogram splits (128 bins), learning rate 0.09, minimum child weight 1 and multiclass softmax loss. Weight each syllable by the inverse size of its training recording and normalize weights to mean one. Choose the highest development criterion across pooled out-of-fold predictions. Ties favor fewer rounds, lower depth and fewer features. The selected augmented depth-four, 120-round model scored 0.6246. The best unaugmented model scored 0.6204. This small difference is a tuning result. It does not establish a generalizable benefit from the three summaries.

Freeze a single booster fitted to the 45 development recordings. The Shiny app and R package load that artifact. Compare test predictions to the development majority class and a class-centroid rule. For the latter, center and scale coefficients using development statistics only, compute the mean vector of each recording, average these centroids within each class, then choose the closest class in squared Euclidean distance.

## Evaluation and interpretation

The held-out booster achieved 1,499/2,004 correct (74.80%), compared with 72.06% for nearest centroid and 48.05% for the majority. Macro F1 was 0.521, macro recall 0.700 and recording-balanced macro recall 0.717. Aggregating class probabilities within each recording and taking the largest mean yielded 12/15 correct recordings. The 95% percentile interval for syllable accuracy was 0.374–0.969 after 4,000 resamples of complete test recordings (seed 511). It is conditional on the training set and unstable with 15 independent clusters. No inferential claim about the difference between algorithms is made.

One-vs-rest ROC AUC averages to 0.980 across ten species. Macro average precision was 0.765, using threshold-grouped, stepwise recall increments. The no-skill mean class prevalence is 0.100. Macro ranking performance and the threshold-free nature of these metrics can conceal poor argmax classification for particular species. Only 6/389 `AdenomeraAndre` calls were correctly classified, 277 calls were assigned to `Rhinellagranulosa`, and only 1/58 `Ameeregatrivittata` calls were correctly classified. One true `Rhinellagranulosa` syllable and three true `OsteocephalusOophagus` syllables appear in the test set. Their recalls of 1.0 are especially fragile. Rare taxa require independent specimens and sites for follow-up.

Permute each raw column over held-out syllables 12 times with seed 598 and recompute the engineered summaries each time. Report loss in recording-balanced macro recall as mean ± permutation SD. C09 (8.79 ± 2.84 percentage points) and C05 (8.65 ± 2.20) lead. The spread measures permutation randomness. It does not capture recording-sampling uncertainty. Feature dependence can produce unlikely perturbed examples.

XGBoost's exact tree contribution routine explains each pre-softmax class margin for every held-out syllable. The mean absolute contribution to the reference-class margin is largest for C13 (1.079), C11 (0.636) and C18 (0.551). This summary gives more weight to species with many syllables. For source data row 284 (ID 7), the model assigns the largest score to `HylaMinuta` (0.328) despite a reference label of `AdenomeraAndre`. Its `HylaMinuta` baseline margin of 0.8005 plus all feature contributions gives a margin of −0.5031. C20 adds 0.5004 while C04 subtracts 0.6552. A negative margin can still give the largest probability when competing margins are lower. All ten margins determine the softmax. The largest additive reconstruction error over the full test set was 3.67 × 10⁻⁶. Attributions explain the fitted decision rule. Correlated coefficients, their RMS summaries and recording conditions limit physiological interpretation.

## Outputs

- [Tuning candidates](results/tuning.csv), [metrics](results/metrics.csv), [confusion matrix](results/confusion.csv) and [species table](results/by_species.csv).
- [Held-out syllable scores](results/heldout_predictions.csv) and [recording-level outcomes](results/test_recordings.csv). `csv_row` counts data rows beginning at one after the header.
- [Permutation estimates](results/permutation.csv), [global TreeSHAP](results/shap_global.csv), [local contributions](results/shap_local.csv) and [case metadata](results/shap_case.csv).
- [Figures](../man/figures) for workflow, discrimination, confusion, interpretation and a local decision. Run `Rscript analysis/figures.R` to redraw them from stored results.
