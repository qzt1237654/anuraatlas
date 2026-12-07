# ANURAATLAS_DATA_DIR is used only when the app sources the package in a
# self-contained deployment. Installed packages locate their own inst/ files.
atlas_resource <- function(...) {
  base <- Sys.getenv("ANURAATLAS_DATA_DIR", unset = "")
  path <- if (nzchar(base)) file.path(base, ...) else system.file(..., package = "anuraatlas")
  if (!nzchar(path) || !file.exists(path)) {
    stop("Missing Anura Atlas resource: ", file.path(...),
         ". Reinstall the package or check the app bundle.", call. = FALSE)
  }
  path
}

predictor_columns <- function() paste0("MFCCs_", seq_len(22L))

read_example_calls <- function() {
  utils::read.csv(atlas_resource("extdata", "example_calls.csv"),
                  check.names = FALSE)
}

atlas_validate <- function(newdata) {
  if (!is.data.frame(newdata) || nrow(newdata) == 0L) {
    stop("Supply a data.frame with at least one call syllable.", call. = FALSE)
  }
  # Accept source headers ('MFCCs_ 1') and read.csv-repaired headers ('MFCCs_.1').
  keys <- sub("^MFCCs_[ .]+([1-9])$", "MFCCs_\\1", trimws(names(newdata)))
  required <- predictor_columns()
  duplicates <- intersect(required, keys[duplicated(keys)])
  if (length(duplicates)) {
    stop("Ambiguous duplicate coefficient columns: ", paste(duplicates, collapse = ", "),
         ".", call. = FALSE)
  }
  missing <- setdiff(required, keys)
  if (length(missing)) {
    stop("Missing coefficient columns: ", paste(missing, collapse = ", "), ".", call. = FALSE)
  }
  x <- as.data.frame(newdata)[, match(required, keys), drop = FALSE]
  names(x) <- required
  for (nm in required) {
    vals <- x[[nm]]
    if (!(is.integer(vals) || is.double(vals)) || is.object(vals) || !is.null(dim(vals))) {
      stop(nm, " must be a numeric column.", call. = FALSE)
    }
    bad <- which(!is.finite(vals) | abs(vals) > 1 + 1e-8)
    if (length(bad)) {
      stop(nm, " in row ", bad[1L], " must be finite and between -1 and 1.",
           call. = FALSE)
    }
  }
  row_max <- apply(abs(as.matrix(x)), 1L, max)
  zero <- which(row_max == 0)
  if (length(zero)) {
    stop("Row ", zero[1L], " has no nonzero coefficients. Supply a normalized syllable.",
         call. = FALSE)
  }
  unscaled <- which(abs(row_max - 1) > 1e-6)
  if (length(unscaled)) {
    stop("Row ", unscaled[1L],
         " is not normalized. Divide all 22 coefficients by that row's largest absolute coefficient.",
         call. = FALSE)
  }
  x
}

predict_scores <- function(newdata) {
  x <- atlas_validate(newdata)
  as.data.frame(atlas_predict_prob(x, atlas_resource("model")), optional = TRUE)
}

predict_species <- function(newdata) {
  scores <- predict_scores(newdata)
  names(scores)[max.col(as.matrix(scores), ties.method = "first")]
}
