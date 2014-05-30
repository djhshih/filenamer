## Set the default delimiter characters
.get.tag.char <- function(tag.char=getOption("tag.char")) {
	if (is.null(tag.char)) '_' else tag.char
}

## Set the default extension character
.get.ext.char <- function(ext.char=getOption("ext.char")) {
	if (is.null(ext.char)) "." else ext.char
}

## Format Date object
.format.date <- function(x) {
	format(x, "%Y-%m-%d");
}

# Format POSIXct object
.format.time <- function(x) {
	format(x, "%H%M%S");
}

# Regular expression match against date format
.grepl.date <- function(x) {
	grepl("^\\d{4}-\\d{2}-\\d{2}(-[A-Z]+)?$", x)
}

# Regular expression match against date format
.grepl.time <- function(x) {
	grepl("^\\d{6}$", x)
}

# Regular expression match against date format
# Date and time are separated by "T", as per ISO 8601 specification
.grepl.date.time <- function(x) {
	grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{6}$", x)
}

# Set date time for a file.name
# @param x          file.name
# @param date.time  date.time character vector (check omitted)
.set.date.time <- function(x, date.time) {
		# date and time are separated by a 'T'
		date.time <- strsplit(date.time, "T", fixed=TRUE)[[1]];
		x$date <- date.time[1];
		x$time <- date.time[2];
		x
}
