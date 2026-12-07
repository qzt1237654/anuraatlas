# Rebuild from the repository root: Rscript analysis/train.R
library(xgboost)
source("R/model-core.R")
source("analysis/evaluate.R")
options(stringsAsFactors = FALSE)
set.seed(215)
out <- "analysis/results"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dir.create("inst/model", recursive = TRUE, showWarnings = FALSE)
dir.create("man/figures", recursive = TRUE, showWarnings = FALSE)
d <- read.csv("inst/extdata/Frogs_MFCCs.csv", check.names = FALSE, strip.white = TRUE)
names(d) <- trimws(names(d))
names(d)[1:22] <- gsub(" ", "", names(d)[1:22], fixed = TRUE)
raw_features <- names(d)[seq_len(22)]
stopifnot(nrow(d) == 7195L, length(raw_features) == 22L,
          all(vapply(d[, raw_features], is.numeric, TRUE)), !anyNA(d))
classes <- sort(unique(d$Species), method = "radix")
k <- length(classes)
encode <- function(labels) match(labels, classes)
groups <- unique(d[c("RecordID", "Species")])
groups <- groups[order(groups$RecordID), ]
stopifnot(!anyDuplicated(groups$RecordID))

# Randomize whole recordings within species. A singleton recording stays in train.
# Sampling indices avoids sample(positive_integer, 1) interpreting its value as 1:n.
groups$split <- "train"
groups$fold <- 0L
for (sp in classes) {
  ii <- which(groups$Species == sp)
  n_hold <- if (length(ii) > 1L) max(1L, round(length(ii) * 0.25)) else 0L
  draw <- ii[sample.int(length(ii))]
  groups$split[head(draw, n_hold)] <- "test"
  keep <- draw[groups$split[draw] == "train"]
  if (length(keep) >= 2L) {
    # Rotating starting folds prevents systematic concentration of the rare classes.
    phase <- sample.int(3L, 1L) - 1L
    groups$fold[keep] <- 1L + ((seq_along(keep) - 1L + phase) %% 3L)
  }
}
groups$n_syllables <- as.integer(table(factor(d$RecordID, levels = groups$RecordID)))
write.csv(groups, file.path(out, "recording_split.csv"), row.names = FALSE)
group_idx <- match(d$RecordID, groups$RecordID)
fold <- groups$fold[group_idx]
train <- groups$split[group_idx] == "train"
test <- !train
stopifnot(!length(intersect(d$RecordID[train], d$RecordID[test])),
          setequal(unique(d$Species[train]), classes))
y <- encode(d$Species)
fit <- function(x, idx, depth, rounds) {
  # Each training recording has equal total weight; mean syllable weight is one.
  inverse_size <- 1 / as.numeric(table(d$RecordID[idx])[as.character(d$RecordID[idx])])
  dm <- xgb.DMatrix(x[idx, , drop = FALSE], label = y[idx] - 1L,
                    weight = inverse_size / mean(inverse_size), nthread = 2L)
  xgb.train(params = list(objective = "multi:softprob", num_class = k, max_depth = depth,
                          eta = 0.09, min_child_weight = 1, subsample = 1,
                          colsample_bytree = 1, tree_method = "hist", max_bin = 128,
                          seed = 215L, nthread = 2L), data = dm, nrounds = rounds,
            verbose = 0)
}
# Out-of-fold predictions are pooled. First average correct calls within each
# recording, then across recordings of each species, then across eligible species.
grid <- expand.grid(depth = c(2L, 4L), rounds = c(60L, 120L), engineered = c(FALSE, TRUE))
grid$cv_score <- NA_real_
for (i in seq_len(nrow(grid))) {
  spec <- grid[i, ]
  x <- atlas_design(d, raw_features, spec$engineered)
  oof <- rep(NA_integer_, nrow(d))
  for (v in 1:3) {
    val <- which(train & fold == v)
    idx <- which(train & fold != v)
    stopifnot(all(classes %in% d$Species[idx]))
    model <- fit(x, idx, spec$depth, spec$rounds)
    oof[val] <- max.col(predict(model, x[val, , drop = FALSE]), ties.method = "first")
  }
  valid <- !is.na(oof)
  grid$cv_score[i] <- group_macro(y[valid], oof[valid], d$RecordID[valid])
  message("Finished configuration ", i, "/", nrow(grid))
}
# Tie break in favour of fewer rounds, shallower trees and then fewer features.
best <- grid[order(-grid$cv_score, grid$rounds, grid$depth, grid$engineered)[1], ]
write.csv(grid, file.path(out, "tuning.csv"), row.names = FALSE)
x <- atlas_design(d, raw_features, best$engineered)
model <- fit(x, which(train), best$depth, best$rounds)
xgb.save(model, "inst/model/species.ubj")
meta <- list(raw_features = raw_features, features = colnames(x), classes = classes,
             engineered = best$engineered, best = best)
saveRDS(meta, "inst/model/metadata.rds", version = 3)
p <- atlas_predict_prob(d[test, , drop = FALSE], "inst/model")
stopifnot(max(abs(p - predict(model, x[test, , drop = FALSE]))) < 1e-6)
pred <- max.col(p, ties.method = "first")
y_test <- y[test]
id <- d$RecordID[test]

# Two reference rules use training data only.
majority <- which.max(tabulate(y[train], nbins = k))
raw_x <- atlas_design(d, raw_features, FALSE)
sd_train <- apply(raw_x[train, , drop = FALSE], 2, sd)
j <- sd_train > 1e-10
z <- scale(raw_x[, j, drop = FALSE], center = colMeans(raw_x[train,j,drop=FALSE]),
           scale = sd_train[j])
centroids <- do.call(rbind, lapply(seq_len(k), function(c) {
  ii <- which(train & y == c)
  centers <- lapply(split(ii, d$RecordID[ii]), function(rr) colMeans(z[rr,,drop=FALSE]))
  colMeans(do.call(rbind, centers))
}))
distance <- sapply(seq_len(k), function(c)
  rowSums(sweep(z[test,,drop=FALSE], 2, centroids[c, ], "-")^2))
centroid <- max.col(-distance, ties.method = "first")

scores <- write_evaluation(d, train, p, pred, centroid, majority, classes, groups, out)
source("analysis/interpret.R", local = TRUE)
source("analysis/figures.R", local = TRUE)
writeLines(capture.output(sessionInfo()), file.path(out, "sessionInfo.txt"))
print(best)
print(scores)
