#' Make path to file name
#'
#' This function creates directories recursively (as necessary) to the 
#' specified file.
#'
#' @param x   file name (\code{character} or \code{file.name})
#' @param ... other arguments passed to \code{\link{dir.create}}
#' @export
#'
#' @examples
#' \dontrun{
#' fn <- as.file.name("path/to/file.txt");
#' make.path(fn);
#' }
#'
make.path <- function(x, ...) UseMethod("make.path");

#' @rdname make.path
#' @param showWarnings  whether to show warnings
#' @param recursive     whether to recursively create all parent directories
#' @export
make.path.file.name <- function(x, showWarnings=FALSE, recursive=TRUE, ...) {
	path <- paste(x$path, collapse=.Platform$file.sep);
	dir.create(path, showWarnings=showWarnings, recursive=recursive, ...);
}

#' @rdname make.path
#' @export
make.path.character <- function(x, ...) {
	make.path(as.file.name(x), ...);
}
