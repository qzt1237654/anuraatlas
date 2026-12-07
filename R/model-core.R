# The model uses one row-normalized, segmented syllable per input row.
atlas_design <- function(newdata, raw_features, engineered) {
  x <- as.matrix(newdata[, raw_features, drop = FALSE])
  storage.mode(x) <- "double"
  colnames(x) <- sprintf("C%02d", seq_len(ncol(x)))
  if (engineered) {
    x <- cbind(x,
               RMS02_06 = sqrt(rowMeans(x[, 2:6, drop = FALSE]^2)),
               RMS07_13 = sqrt(rowMeans(x[, 7:13, drop = FALSE]^2)),
               RMS14_22 = sqrt(rowMeans(x[, 14:22, drop = FALSE]^2)))
  }
  x
}

.atlas_boosters <- new.env(parent = emptyenv())

atlas_predict_prob <- function(newdata, model_dir) {
  key <- normalizePath(model_dir, winslash = "/", mustWork = TRUE)
  if (!exists(key, envir = .atlas_boosters, inherits = FALSE)) {
    entry <- list(meta = readRDS(file.path(key, "metadata.rds")),
                  booster = xgboost::xgb.load(file.path(key, "species.ubj")))
    xgboost::xgb.model.parameters(entry$booster) <- list(nthread = 1L)
    assign(key, entry, envir = .atlas_boosters)
  }
  entry <- get(key, envir = .atlas_boosters, inherits = FALSE)
  x <- atlas_design(newdata, entry$meta$raw_features, entry$meta$engineered)
  ans <- stats::predict(entry$booster, x, strict_shape = TRUE)
  colnames(ans) <- entry$meta$classes
  ans
}
