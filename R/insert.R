#' Insert tag or extension into a file name
#' 
#' This function inserts a tag or extension into a file name.
#' By default, tags are inserted at the ultimate position and extensions
#' at the penultimate position, if possible.
#' (That is, the final file extension will not change, unless the insertion
#' position is specified otherwise or the orginal file name had no extension.)
#' 
#' @param x    file name (\code{character} or \code{file.name})
#' @param ...  other arguments
#' @return modified object of the original type
#' @export
#'
#' @examples
#' f <- as.file.name("data_cat_2012-05-01.txt");
#' g <- insert(f, tag=c("mod", "norm"));
#' stopifnot(as.character(g) == "data_cat_mod_norm_2012-05-01.txt");
#' h <- insert(f, ext="sorted");
#' stopifnot(as.character(h) == "data_cat_2012-05-01.sorted.txt");
#' i <- insert(f, ext="csv", ext.pos=NULL);
#' stopifnot(as.character(i) == "data_cat_2012-05-01.txt.csv");
#' j <- insert(g, tag="qc", tag.pos=2);
#' stopifnot(as.character(j) == "data_cat_qc_mod_norm_2012-05-01.txt");
#'
insert <- function(x, ...) UseMethod("insert");

#' @rdname insert
#' @param tag      one or more tags to insert
#' @param tag.pos  position at which to insert tag
#'                 (NULL: append at end; NA: insert at penultimate position)
#' @param ext      one or more extensions to insert
#' @param ext.pos  position at which to insert extension
#'                 (NULL: append at end; NA: insert at penultimate position)
#' @export
insert.file.name <- function(x, tag=NULL, tag.pos=NULL, ext=NULL, ext.pos=NA, ...) {

	if (!is.null(tag)) {
		if (is.null(x$tag) || is.null(tag.pos)) {
			# insert at end
			x$tag <- c(x$tag, tag);
		} else {
			n <- length(x$tag);
			if (is.na(tag.pos)) {
				# insert at ultimate position
				tag.pos <- n;
			}
			if (tag.pos == 1) {
				x$tag <- c(tag, x$tag);
			} else {
				x$tag <- c(x$tag[1:(tag.pos-1)], tag, x$tag[tag.pos:length(x$tag)]);
			}
		}
	}

	if (!is.null(ext)) {
		if (is.null(x$ext) || is.null(ext.pos)) {
			# insert at end
			x$ext <- c(x$ext, ext);
		} else {
			n <- length(x$ext);
			if (is.na(ext.pos)) {
				# insert at ultimate position
				ext.pos <- n;
			}
			if (ext.pos == 1) {
				x$ext <- c(ext, x$ext);
			} else {
				x$ext <- c(x$ext[1:(ext.pos-1)],
						ext, x$ext[ext.pos:length(x$ext)]);
			}
		}
	}

	return(x);
}

# insert tag or ext at penultimate positions
insert.character <- function(fname, tag=NULL, tag.pos=NA, ext=NULL, ext.pos=NA, tag.char="_", ext.char=".") {

	# Insert tag
	x <- strsplit(fname, tag.char, fixed=TRUE)[[1]];
	if (length(x) == 1 || is.null(tag.pos)) {
		# original fname has no tag: insert tag in front of ext
		# alternative, user specified tag to be inserted in front of ext
		xx <- strsplit(fname, ext.char, fixed=TRUE)[[1]];
		if (length(xx) == 1) {
			# original fname has no ext: append tag
			x <- c(x, tag);
		} else {
			# insert tag in front of ext
			x <- c(paste(c(xx[1], tag), collapse=tag.char), xx[2:length(xx)]);
			# reconstruct fname ahead of time
			x <- paste(x, collapse=ext.char);
		}
	} else {
		# default: insert tag at penultimate position
		if (is.na(tag.pos)) tag.pos <- length(x);
		if (tag.pos == 1) {
			x <- c(tag, x);
		} else {
			x <- c(x[1:(tag.pos-1)], tag, x[tag.pos:length(x)]);
		}
	}

	# Reconstruct fname
	fname <- paste(x, collapse=tag.char);

	# Insert ext
	x <- strsplit(fname, ext.char, fixed=TRUE)[[1]];
	if (length(x) == 1 || is.null(ext.pos)) {
		# original fname has no ext: append ext
		# alternative, user specified ext to be appended at the end
		x <- c(x, ext);
	} else {
		# default: insert ext at penultimate position
		if (is.na(ext.pos)) ext.pos <- length(x);
		if (ext.pos == 1) {
			x <- c(ext, x);
		} else {
			x <- c(x[1:(ext.pos-1)], ext, x[ext.pos:length(x)]);
		}
	}

	# Retrun reconstructed fname
	return( paste(x, collapse=ext.char) );
}
