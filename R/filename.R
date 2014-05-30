#' Utilities for managing file names.
#'
#' \code{filename} provides a S3 class to represent file names, which is 
#' inter-convertible with \code{character}.
#'
#' Either construct a \code{file.name} object with the \code{\link{file.name}}
#' constructor or convert an existing file name from \code{character} to
#' \code{file.name} using \code{\link{as.file.name}}.
#' Then, manage tags and extensions of the \code{file.name} object with
#' \code{\link{insert}}.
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
#' The \code{date} and \code{time} parameters can be specified as
#' \code{character} vectors or date/time objects. If \code{time}
#' is given as a \code{POSIXct}, it will override \code{date}.
#' If these parameters are both \code{NULL}, automated date and time stamping 
#' may be done and is controlled by \code{getOption("timestamp")}.
#' If this option is \code{NULL}, 0, or less,
#' no date or time stamping will be done;
#' if it is 1, only date stamping will be done;
#' if it is 2 or greater, date-time stamping will be done.
#' Set \code{date} or \code{time} to \code{NA} to suppress date or 
#' time stamping for a particular \code{file.name}.
#' Date and time stamps are shown in ISO 8601 date time format
#' (%Y-%m-%dT%H%M%S). Colons are not a legal file name character across
#' platforms and are thus omitted.
#' 
#' @param x     file name stem
#' @param path  path to the file
#' @param tag   tags for the file name
#' @param ext   file extension
#' @param date  date stamp (\code{character} or \code{Date})
#' @param time  time stamp (\code{character} or \code{POSIXct})
#' @return a \code{file.name} object
#' @export
#' 
#' @examples
#' fn <- file.name("data", tag="qc", ext="txt", date="2012-02-02");
#' print(as.character(fn));
#' stopifnot(as.character(fn) == "data_qc_2012-02-02.txt");
#'
file.name <- function(x, path=NULL, tag=NULL, ext=NULL, date=NULL, time=NULL) {
	if (is.character(x)) {
		fstem <- x;
	} else if (is.file.name(x)) {
		fstem <- x$fstem;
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
		list(path=path, fstem=x, tag=tag, ext=ext, date=date, time=time),
		class = "file.name"
	)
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
	fn$date <- NA;
	fn$time <- NA;

	# split path into character vectors
	x <- strsplit(x, .Platform$file.sep, fixed=TRUE)[[1]];
	if (length(x) > 1) {
		fn$path <- x[1:(length(x)-1)];
		# proceed with the last part (file name)
		x <- x[length(x)];
	} else {
		fn$path <- NULL;
	}

	# split file name by the tag character
	# x[1] is the file stem
	# of the remaining elements of x, all but the final is a file name tag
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
	# last[1] could be a date stamp, date-time stamp, or a file name tag
	last <- strsplit(x[length(x)], ext.char, fixed=TRUE)[[1]];

	if (.grepl.date(last[1])) {
		# first token matches date format
		fn$date <- last[1];
	} else if (.grepl.date.time(last[1])) {
		# first token matches date-time format
		fn <- .set.date.time(fn, last[1]);
	} else if (length(x) == 1) {
		# no tags are found, and first token is neither date nor timestmp: 
		# use token as file name stem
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
