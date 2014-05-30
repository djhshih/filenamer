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
#' @param date  new date stamp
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
	x$date <- date;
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
#' @param time  new time stamp
#' @return modified object of the original type
#' @export
#' 
#' @examples
#TODO
#' #x <- "data_norm_2011-01-03T093015.txt";
#' #y1 <- set.time(x, "114530");
#' #y2 <- as.character(set.time(as.file.name(x), "114530"));
#' #stopifnot(y1 == "data_norm_2011-01-03T114530.txt");
#' #stopifnot(y1 == y2);
#'
set.time <- function(x, time) UseMethod("set.time");

#' @export
set.time.file.name <- function(x, time) {
	x$time <- date;
	x
}

#' @export
set.time.character <- function(x, time) {
	as.character(set.time.file.name(as.file.name(x), time))
}

