#' Insert filename or extension tag into a filename
#' 
#' This function inserts a filename or extension tag into a filename.
#' It can also replace a tag in a filename.
#'
#' By default, tags are inserted at the ultimate position and extensions
#' at the penultimate position, if possible.
#' (That is, the final file extension will not change, unless the insertion
#' position is specified otherwise or the orginal filename had no extension.)
#' If \code{replace} is \code{TRUE}, the tag at the indicated position is 
#' replaced by the new tag instead.
#' 
#' @param x    filename (\code{character} or \code{filename})
#' @param ...  unused arguments
#' @return modified object of the original type
#' @export
#'
#' @examples
#' f <- as.filename("data_cat_2012-05-01.txt")
#' g <- insert(f, tag=c("mod", "norm"))
#' stopifnot(as.character(g) == "data_cat_mod_norm_2012-05-01.txt")
#' h <- insert(f, ext="sorted")
#' stopifnot(as.character(h) == "data_cat_2012-05-01.sorted.txt")
#' i <- insert(f, ext="csv", replace=TRUE)
#' stopifnot(as.character(i) == "data_cat_2012-05-01.csv")
#' j <- insert(g, tag="qc", tag.pos=2)
#' stopifnot(as.character(j) == "data_cat_qc_mod_norm_2012-05-01.txt")
#'
insert <- function(x, ...) UseMethod("insert");

#' @rdname insert
#' @param tag      one or more filename tags to insert
#' @param tag.pos  position at which to insert tag
#'                 (\code{NULL}: append at the end or replace tag)
#' @param ext      one or more extension tags to insert
#' @param ext.pos  position at which to insert extension
#'                 (\code{NULL}: insert at penultimate position)
#' @param replace  if \code{TRUE}, filename or extension tag is replaced
#'                 (default: replace last tag)
#' @export
insert.filename <- function(
	x, tag=NULL, tag.pos=NULL, ext=NULL, ext.pos=NULL, replace=FALSE, ...
) {

	if (!is.null(tag)) {
		if (is.null(x$tag)) {
			# set tag
			x$tag <- tag;
		} else {
			n <- length(x$tag);
			if (replace) {
				# replace tag
				if (is.null(tag.pos)) {
					# replace last tag
					tag.pos <- n;
				} else if (tag.pos > n) {
					stop("Attempting to replace nonexistent filename tag")
				}
				x$tag[tag.pos] <- tag;
			} else {
				if (is.null(tag.pos)) {
					# insert at end
					x$tag <- c(x$tag, tag);
				} else if (tag.pos == 1) {
					x$tag <- c(tag, x$tag);
				} else if (tag.pos > n) {
					stop("Attempting to add filename tag at illegal position")
				} else {
					x$tag <- c(x$tag[1:(tag.pos-1)], tag, x$tag[tag.pos:length(x$tag)]);
				}
			}
		}
	}

	if (!is.null(ext)) {
		if (is.null(x$ext)) {
			# set extension
			x$ext <- ext;
		} else {
			n <- length(x$ext);
			if (replace) {
				if (is.null(ext.pos)) {
					# replace last extension
					ext.pos <- n;
				} else if (ext.pos > n) {
					stop("Attempting to replace nonexistent extension tag")
				}
				x$ext[ext.pos] <- ext;
			} else {
				if (is.null(ext.pos)) {
					# insert at ultimate position
					ext.pos <- n;
				}
				if (ext.pos == 1) {
					x$ext <- c(ext, x$ext);
				} else if (ext.pos > n) {
					stop("Attempting to add extension tag at illegal position")
				} else {
					x$ext <- c(x$ext[1:(ext.pos-1)],
							ext, x$ext[ext.pos:length(x$ext)]);
				}
			}
		}
	}

	x
}

#' @rdname insert
#' @export
insert.character <- function(x, ...) {
	as.character(insert.filename(as.filename(x), ...))
}
