#' Insert filename or extension tag and coerce to character
#'
#' This fucntion inserts a tag or extension into a filename and returns
#' a \code{charcter} vector.
#'
#' @param x    a \code{filename} or \code{character}
#' @param ...  arguments passed to \code{\link{insert}}
#' @return a \code{character} vector
#' @export
#'
#' @examples
#' x <- "data.txt";
#' y <- tag(x, "qc");
#' f <- as.filename(x);
#' g <- tag(f, "qc");
#' stopifnot(y == "data_qc.txt");
#' stopifnot(y == g);
#'
tag <- function(x, ...) UseMethod("tag");

#' @export
tag.filename <- function(x, ...) {
	as.character( insert.filename(x, ...) )
}

#' @export
tag.character <- function(x, ...) {
	insert.character(x, ...)
}
