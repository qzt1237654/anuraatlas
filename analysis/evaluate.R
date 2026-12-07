group_macro <- function(truth, prediction, id) {
  by_id <- aggregate(list(acc = as.numeric(truth == prediction)),
                     list(id = id, species = truth), mean)
  mean(tapply(by_id$acc, by_id$species, mean))
}

# Average precision uses threshold-grouped, stepwise recall increments. ROC AUC
# uses the trapezoidal rule on the same tied-score thresholds.
binary_curve <- function(truth, prob) {
  o <- order(prob, decreasing = TRUE)
  z <- truth[o]
  ends <- cumsum(rle(prob[o])$lengths)
  tp <- cumsum(z)[ends]
  fp <- ends - tp
  recall <- c(0, tp / sum(z))
  fpr <- c(0, fp / sum(!z))
  precision <- c(1, tp / (tp + fp))
  list(curve = data.frame(recall, fpr, precision),
       auc = sum(diff(fpr) * (tail(recall, -1L) + head(recall, -1L)) / 2),
       ap = sum(diff(recall) * tail(precision, -1L)))
}

write_evaluation <- function(d, train, p, pred, centroid, majority, classes, groups, out) {
  truth <- match(d$Species[!train], classes)
  truth_factor <- factor(classes[truth], levels = classes)
  id <- d$RecordID[!train]
  k <- length(classes)
  per_model <- function(hat) {
    cm <- table(truth_factor, factor(classes[hat], levels = classes))
    recall <- diag(cm) / rowSums(cm)
    f1 <- 2 * diag(cm) / (rowSums(cm) + colSums(cm))
    c(accuracy = mean(hat == truth), macro_recall = mean(recall), macro_F1 = mean(f1),
      group_macro_recall = group_macro(truth, hat, id))
  }
  score <- rbind(majority = per_model(rep(majority, length(truth))),
                 centroid = per_model(centroid), xgboost = per_model(pred))
  score <- data.frame(model = rownames(score), score, row.names = NULL)
  curves <- vector("list", k)
  auroc <- ap <- numeric(k)
  for (i in seq_len(k)) {
    obj <- binary_curve(truth == i, p[, i])
    auroc[i] <- obj$auc
    ap[i] <- obj$ap
    curves[[i]] <- data.frame(species = classes[i], obj$curve)
  }
  curve <- do.call(rbind, curves)
  saveRDS(curve, file.path(out, "curves.rds"))
  cm <- table(reference = truth_factor, predicted = factor(classes[pred], levels = classes))
  write.csv(as.data.frame.matrix(cm), file.path(out, "confusion.csv"))
  by_class <- data.frame(species = classes, test_recordings = tabulate(
    match(groups$Species[groups$split == "test"], classes), nbins=k),
    syllables = as.integer(rowSums(cm)), precision = as.numeric(ifelse(colSums(cm) == 0,
      0, diag(cm) / colSums(cm))), recall = as.numeric(diag(cm) / rowSums(cm)),
    F1 = as.numeric(2 * diag(cm) / (rowSums(cm) + colSums(cm))),
    AUROC = auroc, AP = ap, prevalence = as.numeric(rowSums(cm) / sum(cm)))
  write.csv(by_class, file.path(out, "by_species.csv"), row.names = FALSE)
  score$macro_AUROC <- c(0.5, NA, mean(auroc))
  score$macro_AP <- c(1/k, NA, mean(ap))
  # Recording-cluster percentile bootstrap for syllable accuracy, retaining
  # the within-recording dependence. This unstratified interval describes
  # sensitivity to the mix of held-out recordings and does not cover retraining.
  rec <- aggregate(list(n = truth, hits = as.integer(pred == truth)), list(id = id),
                   FUN = length)
  rec$hits <- as.numeric(tapply(as.integer(pred == truth), factor(id, levels = rec$id), sum))
  set.seed(511)
  boot <- replicate(4000, {
    i <- sample.int(nrow(rec), nrow(rec), replace = TRUE)
    sum(rec$hits[i]) / sum(rec$n[i])
  })
  score$accuracy_lo <- c(NA, NA, unname(quantile(boot, 0.025)))
  score$accuracy_hi <- c(NA, NA, unname(quantile(boot, 0.975)))
  # Recording decision based on average class probability across its syllables.
  rec_prob <- rowsum(p, id) / as.vector(table(factor(id, levels=rownames(rowsum(p,id)))))
  rec$species <- as.character(d$Species[match(rec$id, d$RecordID)])
  rec$predicted <- classes[max.col(rec_prob[as.character(rec$id),,drop=FALSE],
                                    ties.method="first")]
  write.csv(rec, file.path(out, "test_recordings.csv"), row.names = FALSE)
  write.csv(score, file.path(out, "metrics.csv"), row.names = FALSE, na = "")
  write.csv(data.frame(csv_row = which(!train), RecordID = id, reference = truth_factor,
                       prediction = classes[pred], p, check.names = FALSE),
            file.path(out, "heldout_predictions.csv"), row.names = FALSE)
  score
}
