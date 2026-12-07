# Permute each raw MFCC across all test syllables, recompute dependent summaries,
# and measure loss in species-balanced recall with equal weight per recording.
base_score <- group_macro(y_test, pred, id)
set.seed(598)
repetitions <- 12L
perm <- matrix(NA_real_, nrow = length(raw_features), ncol = repetitions)
for (j in seq_along(raw_features)) {
  for (b in seq_len(repetitions)) {
    perturbed <- d[test, raw_features]
    perturbed[[j]] <- sample(perturbed[[j]])
    hat <- max.col(atlas_predict_prob(perturbed, "inst/model"), ties.method = "first")
    perm[j, b] <- base_score - group_macro(y_test, hat, id)
  }
}
importance <- data.frame(feature = sprintf("C%02d", seq_along(raw_features)),
                         mean_drop = rowMeans(perm), sd_drop = apply(perm, 1, sd))
write.csv(importance, file.path(out, "permutation.csv"), row.names = FALSE)

# Exact TreeSHAP for every held-out row on each class's additive score before
# softmax. XGBoost uses training path covers as its background distribution.
xt <- x[test, , drop = FALSE]
phi <- predict(model, xt, predcontrib = TRUE, approxcontrib = FALSE, strict_shape = TRUE)
margin <- predict(model, xt, outputmargin = TRUE, strict_shape = TRUE)
err <- max(abs(apply(phi, c(1, 2), sum) - margin))
stopifnot(err < 0.0001)
j <- seq_len(ncol(xt))
truth_phi <- vapply(j, function(f)
  phi[cbind(seq_len(nrow(xt)), y_test, f)], numeric(nrow(xt)))
global <- data.frame(feature = colnames(xt),
                     mean_abs_true_margin = colMeans(abs(truth_phi)),
                     mean_abs_all_margins = apply(abs(phi[,,j,drop=FALSE]), 3, mean))
write.csv(global, file.path(out, "shap_global.csv"), row.names = FALSE)
# Deterministic case study: first held-out syllable in the source CSV,
# explained for its highest-scoring class (whether correct or incorrect).
row <- 1L
cls <- pred[row]
local <- data.frame(feature = c(colnames(xt), "BIAS"), value = c(xt[row, ], NA_real_),
                    contribution = phi[row, cls, ])
write.csv(local, file.path(out, "shap_local.csv"), row.names = FALSE)
case <- data.frame(csv_row = which(test)[row], record_id = id[row],
                   reference = classes[y_test[row]], prediction = classes[cls],
                   score = p[row, cls], margin = margin[row, cls], max_additivity_error = err)
write.csv(case, file.path(out, "shap_case.csv"), row.names = FALSE)
