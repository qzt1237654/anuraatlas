library(anuraatlas)
calls <- read_example_calls()
stopifnot(identical(names(calls), predictor_columns()), identical(dim(calls), c(10L, 22L)))
labels <- predict_species(calls)
scores <- predict_scores(calls)
stopifnot(is.character(labels), length(labels) == nrow(calls), !anyNA(labels),
          identical(dim(scores), c(10L, 10L)),
          max(abs(rowSums(scores) - 1)) < 1e-5,
          all(as.matrix(scores) >= 0), all(as.matrix(scores) <= 1),
          identical(labels, names(scores)[max.col(as.matrix(scores), ties.method = "first")]))
single <- predict_species(calls[3, , drop = FALSE])
stopifnot(identical(single, labels[3]))
shuffled <- calls[ncol(calls):1]
shuffled$Species <- "metadata ignored"
stopifnot(identical(predict_species(shuffled), labels))
source_headers <- calls
names(source_headers)[1:9] <- paste("MFCCs_", seq_len(9L))
stopifnot(identical(predict_species(source_headers), labels))
names(source_headers) <- make.names(names(source_headers))
stopifnot(identical(predict_species(source_headers), labels))
fails <- function(x) inherits(try(predict_species(x), silent = TRUE), "try-error")
stopifnot(fails(calls[, -3]), fails(calls[0, ]), fails(as.matrix(calls)))
bad <- calls
bad$MFCCs_1[2] <- Inf
stopifnot(fails(bad))
stopifnot(fails(calls * 0.5))
bad$MFCCs_1[2] <- -1.1
stopifnot(fails(bad))
bad$MFCCs_1 <- as.character(calls$MFCCs_1)
stopifnot(fails(bad))
bad <- calls
bad[["MFCCs_ 1"]] <- bad$MFCCs_1
stopifnot(fails(bad))
bad <- calls
bad[1, ] <- 0
stopifnot(fails(bad))
