#' Utilities for managing file names.
#'
#' \code{filename} provides a S3 class to represent file names, which is 
#' inter-convertible with \code{character}.
#'
#' Either construct a \code{file.name} object with the \code{\link{file.name}}
#' constructor or convert an existing file name from \code{character} to
#' \code{file.name} using \code{\link{as.file.name}}.
#' Then, manage tags and extensions of the \code{file.name} object with
#' \code{\link{insert}} or \code{\link{replace}}.
#' Use \code{\link{tag}} to quickly add a tag to a file name (as a
#' \code{character} or \code{file.name}.
#' Similarly, the functions \code{\link{set.path}}, \code{\link{set.ext}}, 
#' \code{\link{set.date}}, and \code{\link{set.time}} can be used
#' on both \code{character} or \code{file.name} to modify file names.
#'
#' @docType package
#' @name filename
NULL

#' Create a file name.
#'
#' This function creates a \code{file.name} object with a file path, tags, 
#' extensions, date stamp or time stamp.
#' 
#' @param x     file name stem
#' @param path  path to the file
#' @param tag   tags for the file name
#' @param ext   file extension
#' @param date  date stamp (\code{character})
#' @param time  time stamp (\code{character})
#' @return a \code{file.name} object
#' @export
#' 
#' @examples
#' fn <- file.name("data", tag="qc", ext="txt", date="2012-02-02");
#' print(as.character(fn));
#' stopifnot(as.character(fn) == "data_qc_2012-02-02.txt");
#'
file.name <- function(x, path=NULL, tag=NULL, ext=NULL, date=TRUE, time=FALSE) {
	if (is(x, "character")) {
		fn <- structure(
			list(path=path, fstem=x, tag=tag, ext=ext, date=date, time=time),
			class = "file.name"
		);
	} else if (is(x, "file.name")) {
		fn <- x;
	}
	return(fn);
}

#' Type checking for file.name
#' 
#' This function returns \code{TRUE} if its argument is a \code{file.name}
#' and \code{FALSE} otherwise.
#'
#' @param x   object to check
#' @return a \code{logical} value
#'
is.file.name <- function(x) inherits(x, "file.name");

#' Coerce to a file.name
#'
#' This function coerces an object into a \code{file.name}, if possible.
#'
#' @param x    a \code{character} or a \code{file.name}
#' @param ...  other arguments
#' @return a \code{file.name} object
#' @export
#'
#' @examples
#' fn <- as.file.name("data_raw_2011-01-01.txt");
#' str(fn);
#' stopifnot(fn$fstem == "data");
#' stopifnot(fn$tag == "raw");
#' stopifnot(fn$ext == "txt");
#' stopifnot(fn$date == "2011-01-01");
#'
as.file.name <- function(x, ...) {
	UseMethod("as.file.name")
}

#' @rdname as.file.name
#' @export
as.file.name.file.name <- function(x, ...) {
	return(x);
}

#' @rdname as.file.name
#' @param tag.char  character to delimit tags, defaults to \code{'_'}
#' @export
as.file.name.character <- function(
  x, tag.char=getOption("tag.char"), ...
) {
	tag.char <- .get.tag.char(tag.char);
	ext.char <- .get.ext.char();

	fn <- file.name("");
	fn$date <- FALSE;

	# split path into character vectors
	x <- strsplit(x, .Platform$file.sep, fixed=TRUE)[[1]];
	if (length(x) > 1) {
		fn$path <- x[1:(length(x)-1)];
		# proceed with the last part (file name)
		x <- x[length(x)];
	} else {
		fn$path <- NULL;
	}

	# split file stem from tags
	x <- strsplit(x, tag.char, fixed=TRUE)[[1]];

	if (length(x) > 1) {
		# tag are found
		fn$fstem <- x[1];
		if (length(x) > 2) {
			# add all but the final tag, which will be added later
			fn$tag <- x[2:(length(x)-1)];
		}
		
	}

	last <- strsplit(x[length(x)], ext.char, fixed=TRUE)[[1]];
	if (length(grep("^\\d+-\\d+-\\d+(-[A-Z]+)?$", last[1])) > 0) {
		# first token matches date format
		fn$date <- last[1];
	} else if (length(grep("^\\d+-\\d+-\\d+_\\d+-\\d+-\\d+$", last[1])) > 0) {
		# first token matches timestamp format: set time flag
		fn$time <- TRUE;
	} else if (length(x) == 1) {
		# no tag are found, and first token is neither date nor timestmp: use token as file name stem
		fn$fstem <- last[1];
	} else {
		# first token is the final tag: append it
		fn$tag <- c(fn$tag, last[1]);
	}

	if (length(last) > 1) {
		# ext are found
		fn$ext <- last[2:length(last)];
	}

	return(fn);
}

#' Coerce a character to a file.name
#' 
#' This function coerces a \code{file.name} into a character.
#'
#' @param x         a \code{file.name} object
#' @param tag.char  character to delimit tags, defaults to \code{'_'}
#' @param ...       unused arguments
#' @return a \code{character} vector
#' @export
#'
#' @examples
#' x <- "data_post_2011-01-02";
#' fn <- as.file.name(x);
#' y <- as.character(fn);
#' print(y);
#' stopifnot(x == y);
#'
as.character.file.name <- function(
  x, tag.char=getOption("tag.char"), ...
) {
	tag.char <- .get.tag.char(tag.char);
	ext.char <- .get.ext.char();

	y <- c(x$fstem, x$tag);
	# remove empty elements
	y <- y[y != ""];
	if (is(x$date, "logical")) {
		if (x$date) {
			y <- c(y, format(Sys.Date(), "%Y-%m-%d"));
		} else {
			if (x$time) y <- c(y, format(Sys.time(), "%Y-%m-%d_%H-%M-%S"));
		}
	} else if (is(x$date, "character")) {
		y <- c(y, x$date);
	} else if (is(x$date, "Date")) {
		y <- c(y, as.character(x$date));
	}

	# apply tags, extensions, and path
	fname <- paste(y, collapse=tag.char);
	fname <- paste(c(fname, x$ext), collapse=ext.char);
	paste(c(x$path, fname), collapse=.Platform$file.sep)
}
