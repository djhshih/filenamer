#' Insert file name or extension tag and coerce to character
#'
#' This fucntion inserts a tag or extension into a file name and returns
#' a \code{charcter} vector.
#'
#' @param x    a \code{file.name} or \code{character}
#' @param ...  arguments passed to \code{\link{insert}}
#' @return a \code{character} vector
#' @export
#'
#' @examples
#' x <- "data.txt";
#' y <- tag(x, "qc");
#' f <- as.file.name(x);
#' g <- tag(f, "qc");
#' stopifnot(y == "data_qc.txt");
#' stopifnot(y == g);
#'
tag <- function(x, ...) UseMethod("tag");

#' @export
tag.file.name <- function(x, ...) {
	as.character( insert.file.name(x, ...) )
}

#' @export
tag.character <- function(x, ...) {
	insert.character(x, ...)
}
