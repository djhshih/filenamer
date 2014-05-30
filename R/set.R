#' Set path in file name
#'
#' This function sets the path in a file name.
#' 
#' @param x     a \code{character} or a \code{file.name}
#' @param path  new path to file
#' @return modified object of the original type
#' @export
#' 
#' @examples
#' x <- "path/data_norm.txt";
#' y1 <- set.path(x, "new_path");
#' y2 <- as.character(set.path(as.file.name(x), "new_path"));
#' print(y1);
#' print(y2);
#' stopifnot(y1 == "new_path/data_norm.txt");
#' stopifnot(y1 == y2);
#'
set.path <- function(x, path) UseMethod("set.path");

#' @export
set.path.file.name <- function(x, path) {
	if (length(path) == 1) {
		# path is not already split, so split it
		path <- strsplit(path, .Platform$file.sep, fixed=TRUE)[[1]];
	}
	x$path <- path;
	x
}

#' @export
set.path.character <- function(x, path) {
	as.character(set.path.file.name(as.file.name(x), path))
}

#' Set file extension
#'
#' This function sets the extension in a file name.
#' 
#' @param x     a \code{character} or a \code{file.name}
#' @param ext   new file extension
#' @return modified object of the original type
#' @export
#' 
#' @examples
#' x <- "data_norm_2011-01-03.txt";
#' y1 <- set.ext(x, "csv");
#' y2 <- as.character(set.ext(as.file.name(x), "csv"));
#' stopifnot(y1 == "data_norm_2011-01-03.csv");
#' stopifnot(y1 == y2);
#'
set.ext <- function(x, ext) UseMethod("set.ext");

#' @export
set.ext.file.name <- function(x, ext) {
	if (length(ext) == 1) {
		# extension is not already split, so split it
		ext <- strsplit(ext, .get.ext.char(), fixed=TRUE)[[1]];
	}
	x$ext <- ext;
	x
}

#' @export
set.ext.character <- function(x, ext) {
	as.character(set.ext.file.name(as.file.name(x), ext))
}

#' Set date stamp in file name
#'
#' This function sets the date stamp in a file name.
#' 
#' @param x     a \code{character} or a \code{file.name}
#' @param date  new date stamp (\code{character} or \code{Date})
#' @return modified object of the original type
#' @export
#' 
#' @examples
#' x <- "data_norm_2011-01-03.txt";
#' y1 <- set.date(x, "2011-01-05");
#' y2 <- as.character(set.date(as.file.name(x), "2011-01-05"));
#' stopifnot(y1 == "data_norm_2011-01-05.txt");
#' stopifnot(y1 == y2);
#'
set.date <- function(x, date) UseMethod("set.date");

#' @export
set.date.file.name <- function(x, date) {
	if (is.character(date)) {
		if (!.grepl.date(date)) {
			stop("Invalid date format");
		}
		x$date <- date;
	} else if (is(date, "Date")) {
		x$date <- .format.date(date);
	} else {
		stop("`date` must be a character or a Date object");
	}
	x
}

#' @export
set.date.character <- function(x, date) {
	as.character(set.date.file.name(as.file.name(x), date))
}

#' Set time stamp in file name
#'
#' This function sets the time stamp in a file name.
#' 
#' @param x     a \code{character} or a \code{file.name}
#' @param time  new time stamp (\code{character} or \code{POSIXct})
#' @return modified object of the original type
#' @export
#' 
#' @examples
#' x <- "data_norm_2011-01-03T093015.txt";
#' y1 <- set.time(x, "114530");
#' y2 <- as.character(set.time(as.file.name(x), "114530"));
#' stopifnot(y1 == "data_norm_2011-01-03T114530.txt");
#' stopifnot(y1 == y2);
#' y3 <- set.time(x, "2011-05-05T101500");
#' print(y3);
#' stopifnot(y3 == "data_norm_2011-05-05T101500.txt");
#'
set.time <- function(x, time) UseMethod("set.time");

#' @export
set.time.file.name <- function(x, time) {
	if (is.character(time)) {
		if (.grepl.time(time)) {
			if (is.na(x$date)) {
				stop("file.name `x` has no date stamp; cannot apply only time stamp without date stamp");
			} else {
				x$time <- time;
			}
		} else if (.grepl.date.time(time)) {
			x <- .set.date.time(x, time);
		} else {
			stop("Invalid time or date-time format");
		}
	} else if (is(time, "POSIXct")) {
		x$date <- .format.date(time);
		x$time <- .format.time(time);
	} else {
		stop("`time` must be a character or POSIXct object");
	}
	x
}

#' @export
set.time.character <- function(x, time) {
	as.character(set.time.file.name(as.file.name(x), time))
}

