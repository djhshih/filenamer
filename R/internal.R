## Set the default delimiter characters
.get_tag_char <- function(tag.char=getOption("tag.char")) {
	if (is.null(tag.char)) '_' else tag.char
}

## Set the default extension character
.get_ext_char <- function(ext.char=getOption("ext.char")) {
	if (is.null(ext.char)) "." else ext.char
}

## Format Date object
.format_date <- function(x) {
	format(x, "%Y-%m-%d");
}

# Format POSIXct object
.format_time <- function(x) {
	format(x, "%H%M%S");
}

# Regular expression match against date format
.grepl_date <- function(x) {
	grepl("^\\d{4}-\\d{2}-\\d{2}(-[A-Z]+)?$", x)
}

# Regular expression match against date format
.grepl_time <- function(x) {
	grepl("^\\d{6}$", x)
}

# Regular expression match against date format
# Date and time are separated by "T", as per ISO 8601 specification
.grepl_datetime <- function(x) {
	grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{6}$", x)
}

# Set datetime for a filename
# @param x          filename
# @param datetime  datetime character vector (check omitted)
.set_datetime <- function(x, datetime) {
		# date and time are separated by a 'T'
		datetime <- strsplit(datetime, "T", fixed=TRUE)[[1]];
		x$date <- datetime[1];
		x$time <- datetime[2];
		x
}
