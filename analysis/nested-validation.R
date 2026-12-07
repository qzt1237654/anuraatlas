# An independent sensitivity analysis. Run from the package source directory.
# The saved deployment model and the original holdout are left intact.
library(xgboost)
source("R/model-core.R")
source("analysis/evaluate.R")
calls <- read.csv("inst/extdata/Frogs_MFCCs.csv", check.names = FALSE)
names(calls)[1:22] <- gsub(" ", "", names(calls)[1:22], fixed = TRUE)
raw_features <- names(calls)[1:22]
species <- sort(unique(calls$Species), method = "radix")
labels <- match(calls$Species, species)
recordings <- unique(calls[c("RecordID", "Species")])

assign_folds <- function(groups, n_folds) {
  result <- integer(nrow(groups))
  for (s in species) {
    idx <- which(groups$Species == s)
    stopifnot(length(idx) >= n_folds)
    slots <- rep(sample.int(n_folds), length.out = length(idx))
    result[idx[sample.int(length(idx))]] <- slots
  }
  result
}

fit_predict <- function(x, train, valid, depth, rounds) {
  stopifnot(!length(intersect(calls$RecordID[train], calls$RecordID[valid])),
            setequal(calls$Species[train], species))
  record_sizes <- table(calls$RecordID[train])
  weights <- 1 / as.numeric(record_sizes[as.character(calls$RecordID[train])])
  dm <- xgb.DMatrix(x[train, , drop = FALSE], label = labels[train] - 1L,
                    weight = weights / mean(weights), nthread = 2L)
  fit <- xgb.train(list(objective = "multi:softprob", num_class = length(species),
                        max_depth = depth, eta = .09, min_child_weight = 1,
                        subsample = 1, colsample_bytree = 1, tree_method = "hist",
                        max_bin = 128, nthread = 2L, seed = 215L),
                   dm, nrounds = rounds, verbose = 0)
  predict(fit, x[valid, , drop = FALSE], strict_shape = TRUE)
}
set.seed(416)
recordings$outer <- assign_folds(recordings, 3L)
outer <- recordings$outer[match(calls$RecordID, recordings$RecordID)]
grid <- expand.grid(depth = c(2L, 4L), rounds = c(60L, 120L), engineered = c(FALSE, TRUE))
features <- lapply(c(FALSE, TRUE), function(b) atlas_design(calls, raw_features, b))
pred <- matrix(NA_real_, nrow(calls), length(species), dimnames = list(NULL, species))
out <- "analysis/results"
grids <- list()
for (fold in 1:3) {
  pool <- recordings[recordings$outer != fold, , drop = FALSE]
  pool$inner <- assign_folds(pool, 2L)
  inner <- pool$inner[match(calls$RecordID, pool$RecordID)]
  tune <- grid
  for (i in seq_len(nrow(tune))) {
    oof <- rep(NA_integer_, nrow(calls))
    x <- features[[as.integer(tune$engineered[i]) + 1L]]
    for (v in 1:2) {
      valid <- which(inner == v)
      probs <- fit_predict(x, which(inner != v), valid, tune$depth[i], tune$rounds[i])
      oof[valid] <- max.col(probs, ties.method = "first")
    }
    idx <- which(!is.na(inner))
    tune$score[i] <- group_macro(labels[idx], oof[idx], calls$RecordID[idx])
  }
  selected <- order(-tune$score, tune$rounds, tune$depth, tune$engineered)[1L]
  best <- tune[selected, ]
  tune$selected <- seq_len(nrow(tune)) == selected
  tune$outer_fold <- fold
  grids[[fold]] <- tune
  x <- features[[as.integer(best$engineered) + 1L]]
  pred[outer == fold, ] <- fit_predict(x, which(outer != fold), which(outer == fold),
                                       best$depth, best$rounds)
  message("Nested sensitivity fold ", fold, " of 3 complete")
}
stopifnot(!anyNA(pred), max(abs(rowSums(pred) - 1)) < 1e-5)
hat <- max.col(pred, ties.method = "first")
class_stats <- do.call(rbind, lapply(seq_along(species), function(i) {
  ix <- labels == i
  rank_metrics <- binary_curve(ix, pred[,i])
  data.frame(species=species[i], recordings=length(unique(calls$RecordID[ix])),
             n=sum(ix), recall=mean(hat[ix]==i), recording_mean_recall=
               mean(tapply(hat[ix]==i, calls$RecordID[ix], mean)),
             F1=2*sum(ix & hat==i)/(sum(ix)+sum(hat==i)),
             AUROC=rank_metrics$auc, AP=rank_metrics$ap)
}))
summary <- data.frame(accuracy=mean(hat==labels), macro_recall=mean(class_stats$recall),
                      group_macro_recall=mean(class_stats$recording_mean_recall),
                      macro_F1=mean(class_stats$F1), macro_AUROC=mean(class_stats$AUROC),
                      macro_AP=mean(class_stats$AP))
write.csv(recordings, file.path(out, "nested_recording_folds.csv"), row.names = FALSE)
write.csv(do.call(rbind, grids), file.path(out, "nested_tuning.csv"), row.names = FALSE)
write.csv(summary, file.path(out, "nested_metrics.csv"), row.names = FALSE)
write.csv(class_stats, file.path(out, "nested_by_species.csv"), row.names = FALSE)
write.csv(data.frame(csv_row=seq_len(nrow(calls)), RecordID=calls$RecordID,
                     outer_fold=outer, reference=calls$Species, prediction=species[hat]),
          file.path(out, "nested_predictions.csv"), row.names=FALSE)
print(summary)
