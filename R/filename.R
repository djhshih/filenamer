#' Utilities for managing filenames.
#'
#' \code{filename} provides a S3 class to represent filenames, which is 
#' inter-convertible with \code{character}.
#'
#' Either construct a \code{filename} object with the \code{\link{filename}}
#' constructor or convert an existing filename from \code{character} to
#' \code{filename} using \code{\link{as.filename}}.
#' Then, manage filename and extension tags of the \code{filename} object with
#' \code{\link{insert}}.
#'
#' The functions \code{\link{set_fpath}}, \code{\link{set_fext}}, 
#' \code{\link{set_fdate}}, and \code{\link{set_ftime}} can be used
#' on both \code{character} or \code{filename} to modify filenames.
#'
#' Use \code{\link{tag}} to quickly add or replace a tag on a filename (as a
#' \code{character} or \code{filename} and coerce into a \code{character}.
#'
#' @docType package
#' @name filename
NULL

#' Create a filename.
#'
#' This function creates a \code{filename} object with a file path, tags, 
#' extensions, date stamp or date-time stamp.
#' 
#' The \code{date} and \code{time} parameters can be specified as
#' \code{character} vectors or date/time objects. If \code{time}
#' is given as a \code{POSIXct}, it will override \code{date}.
#' If these parameters are both \code{NULL}, automated date and time stamping 
#' may be done and is controlled by \code{getOption("timestamp")}.
#' If this option is \code{NULL}, 0, or less,
#' no date or time stamping will be done;
#' if it is 1, only date stamping will be done;
#' if it is 2 or greater, date-time stamping will be done (default).
#' Set \code{date} or \code{time} to \code{NA} to suppress date or 
#' time stamping for a particular \code{filename}.
#' Date and time stamps are shown in ISO 8601 date-time format
#' (%Y-%m-%dT%H%M%S). Colons are not a legal filename character across
#' platforms and are thus omitted.
#' 
#' @param x     filename stem
#' @param path  path to the file
#' @param tag   tags for the filename
#' @param ext   file extension
#' @param date  date stamp (\code{character} or \code{Date})
#' @param time  time stamp (\code{character} or \code{POSIXct})
#' @return a \code{filename} object
#' @export
#' 
#' @examples
#' fn <- filename("data", tag="qc", ext="txt", date="2012-02-02")
#' print(as.character(fn))
#' stopifnot(as.character(fn) == "data_qc_2012-02-02.txt")
#'
filename <- function(x, path=NULL, tag=NULL, ext=NULL, date=NULL, time=NULL) {
	if (is.character(x)) {
		fstem <- x;
	} else if (is.filename(x)) {
		fstem <- x$fstem;
		if (is.null(path)) path <- x$path;
		if (is.null(tag)) tag <- x$tag;
		if (is.null(ext)) ext <- x$ext;
		if (is.null(date)) date <- x$date;
		if (is.null(time)) time <- x$time;
	}

	if (is.null(date) && is.null(time)) {
		# use automated stamping
		stamp <- getOption("timestamp");
		if (is.null(stamp) || stamp <= 0) {
			# no stamping
			date <- NA;
			time <- NA;
		} else if (stamp == 1) {
			# only date stamping
			date <- format(Sys.Date(), "%Y-%m-%d");
			time <- NA;
		} else {
			# date-time stamping
			s <- Sys.time();
			date <- format(s, "%Y-%m-%d");
			time <- format(s, "%H%M%S");
		}
	} else if (is(time, "POSIXct")) {
		# set both date and time stamp based on `time` parameter
		date <- format(time, "%Y-%m-%d");
		time <- format(time, "%H%M%S");
	} else if (is(date, "Date")) {
		# set only date stamp
		date <- as.character(date);
		time <- NA;
	} else if (is.null(time)) {
		# time alone is NULL, date is specified: no time stamping
		time <- NA;
	}

	# date and time should already have been converted to character or NA
	stopifnot(is.character(date) || is.na(date));
	stopifnot(is.character(time) || is.na(time));

	structure(
		list(fstem=fstem, path=path, tag=tag, ext=ext, date=date, time=time),
		class = "filename"
	)
}

#' Type checking for filename
#' 
#' This function returns \code{TRUE} if its argument is a \code{filename}
#' and \code{FALSE} otherwise.
#'
#' @param x   object to check
#' @return a \code{logical} value
#'
is.filename <- function(x) inherits(x, "filename");

#' Coerce to a filename
#'
#' This function coerces an object into a \code{filename}, if possible.
#'
#' @param x    a \code{character} or a \code{filename}
#' @param ...  other arguments
#' @return a \code{filename} object
#' @export
#'
#' @examples
#' fn <- as.filename("data_raw_2011-01-01.txt")
#' str(fn)
#' stopifnot(fn$fstem == "data")
#' stopifnot(fn$tag == "raw")
#' stopifnot(fn$ext == "txt")
#' stopifnot(fn$date == "2011-01-01")
#'
as.filename <- function(x, ...) {
	UseMethod("as.filename")
}

#' @rdname as.filename
#' @export
as.filename.filename <- function(x, ...) {
	return(x);
}

#' @rdname as.filename
#' @param tag.char  character to delimit tags, defaults to \code{'_'}
#' @export
as.filename.character <- function(
  x, tag.char=getOption("tag.char"), ...
) {
	tag.char <- .get_tag_char(tag.char);
	ext.char <- .get_ext_char();

	fn <- filename("");
	fn$date <- NA;
	fn$time <- NA;

	# split path into character vectors
	y <- strsplit(x, .Platform$file.sep, fixed=TRUE)[[1]];
	if (substr(x, nchar(x), nchar(x)) == .Platform$file.sep) {
		# filepath ends with "/": target is a directory (filename is empty)
		fn$path <- y;
		return(fn);
	} else {
		# target is a file
		if (length(y) > 1) {
			fn$path <- y[1:(length(y)-1)];
			# proceed with the last part (filename)
			x <- y[length(y)];
		} else {
			# filename has no filepath
			fn$path <- NULL;
		}
	}

	# split filename by the tag character
	# x[1] is the file stem
	# of the remaining elements of x, all but the final is a filename tag
	# the last element of x will need to be split further
	x <- strsplit(x, tag.char, fixed=TRUE)[[1]];

	if (length(x) > 1) {
		# tag are found
		fn$fstem <- x[1];
		if (length(x) > 2) {
			# add all but the final tag, which will be added later
			fn$tag <- x[2:(length(x)-1)];
		}
		
	}

	# split the last element of x by the extension character
	# last[1] could be a date stamp, date-time stamp, or a filename tag
	last <- strsplit(x[length(x)], ext.char, fixed=TRUE)[[1]];

	if (.grepl_date(last[1])) {
		# first token matches date format
		fn$date <- last[1];
	} else if (.grepl_datetime(last[1])) {
		# first token matches date-time format
		fn <- .set_fdatetime(fn, last[1]);
	} else if (length(x) == 1) {
		# no tags are found, and first token is neither date nor timestmp: 
		# use token as filename stem
		fn$fstem <- last[1];
	} else {
		# first token is the final tag: append it
		fn$tag <- c(fn$tag, last[1]);
	}

	if (length(last) > 1) {
		# all remaining elements of `last` are extensions
		fn$ext <- last[2:length(last)];
	}

	fn
}

#' Coerce a character to a filename
#' 
#' This function coerces a \code{filename} into a character.
#'
#' @param x         a \code{filename} object
#' @param tag.char  character to delimit tags, defaults to \code{'_'}
#' @param ...       unused arguments
#' @return a \code{character} vector
#' @export
#'
#' @examples
#' x <- "data_post_2011-01-02.txt"
#' fn <- as.filename(x)
#' y <- as.character(fn)
#' print(y)
#' stopifnot(x == y)
#'
as.character.filename <- function(
  x, tag.char=getOption("tag.char"), ...
) {
	tag.char <- .get_tag_char(tag.char);
	ext.char <- .get_ext_char();

	y <- c(x$fstem, x$tag);

	# remove empty elements
	y <- y[y != ""];

	if (!is.na(x$date)) {
		if (!is.na(x$time)) {
			y <- c(y, paste(x$date, x$time, sep="T"));
		} else {
			y <- c(y, x$date);
		}
	}

	# concatentate stem, tags, extensions, and path
	fname <- paste(y, collapse=tag.char);
	fname <- paste(c(fname, x$ext), collapse=ext.char);
	paste(c(x$path, fname), collapse=.Platform$file.sep)
}
