
file.name <- function(x, path=".", tag=NULL, ext=NULL, date=TRUE, timestamp=FALSE) {
	if (is(x, "character")) {
		fn <- structure(
			list(path=path, fstem=x, tag=tag, ext=ext, date=date, timestamp=timestamp),
			class = "file.name"
		);
	} else if (is(x, "file.name")) {
		fn <- x;
	}
	return(fn);
}

is.file.name <- function(x) inherits(x, "file.name");

as.file.name <- function(x, ...) UseMethod("as.file.name");

as.file.name.file.name <- function(x, tag.char="_", ext.char=".") {
	return(x);
}

as.file.name.character <- function(x, tag.char="_", ext.char=".") {
	fn <- file.name("");
	fn$date <- FALSE;

	# split path into character vectors
	x <- strsplit(x, .Platform$file.sep, fixed=TRUE)[[1]];
	if (length(x) > 1) {
		fn$path <- x[1:(length(x)-1)];
		# proceed with the last part (file name)
		x <- x[length(x)];
	} else {
		fn$path <- ".";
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
		# first token matches timestamp format: set timestamp flag
		fn$timestamp <- TRUE;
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

as.character.file.name <- function(fn, tag.char="_", ext.char=".") {
	x <- c(fn$fstem, fn$tag);
	# remove empty elements
	x <- x[x != ""];
	if (is(fn$date, "logical")) {
		if (fn$date) {
			x <- c(x, format(Sys.Date(), "%Y-%m-%d"));
		} else {
			if (fn$timestamp) x <- c(x, format(Sys.time(), "%Y-%m-%d_%H-%M-%S"));
		}
	} else if (is(fn$date, "character")) {
		x <- c(x, fn$date);
	} else if (is(fn$date, "Date")) {
		x <- c(x, as.character(fn$date));
	}
	fname <- paste(x, collapse=tag.char);
	fname <- paste(c(fname, fn$ext), collapse=ext.char);
	return( paste(c(fn$path, fname), collapse=.Platform$file.sep) );
}

set.date <- function(x, ...) UseMethod("set.date");


set.date.file.name <- function(fname, date) {
	fname$date <- date;
	return(fname);
}

set.date.character <- function(fname, date) {
	fname <- as.file.name(fname);
	fname$date <- date;
	return(as.character(fname));
}

set.path <- function(x, ...) UseMethod("set.path");

set.path.file.name <- function(fname, path) {
	path <- strsplit(path, .Platform$file.sep, fixed=TRUE)[[1]];
	fname$path <- path;
	return(fname);
}

set.path.character <- function(fname, path) {
	path <- strsplit(path, .Platform$file.sep, fixed=TRUE)[[1]];
	fname <- as.file.name(fname);
	fname$path <- path;
	return(as.character(fname));
}


make.path <- function(x, ...) UseMethod("make.path");

make.path.file.name <- function(fname, showWarnings=FALSE, recursive=TRUE, ...) {
	path <- paste(fname$path, collapse=.Platform$file.sep);
	dir.create(path, showWarnings=showWarnings, recursive=recursive, ...);
}

make.path.character <- function(fname) {
	fname <- as.file.name(fname);
	make.path(fname);
}

insert <- function(x, ...) UseMethod("insert");

insert.file.name <- function(fname, tag=NULL, tag.pos=NULL, ext=NULL, ext.pos=NA) {
	# NA - insert at penultimate
	# NULL - append at end

	if (!is.null(tag)) {
		if (is.null(fname$tag) || is.null(tag.pos)) {
			# insert at end
			fname$tag <- c(fname$tag, tag);
		} else {
			n <- length(fname$tag);
			if (is.na(tag.pos)) {
				# insert at ultimate position
				tag.pos <- n;
			}
			if (tag.pos == 1) {
				fname$tag <- c(tag, fname$tag);
			} else {
				fname$tag <- c(fname$tag[1:(tag.pos-1)], tag, fname$tag[tag.pos:length(fname$tag)]);
			}
		}
	}

	if (!is.null(ext)) {
		if (is.null(fname$ext) || is.null(ext.pos)) {
			# insert at end
			fname$ext <- c(fname$ext, ext);
		} else {
			n <- length(fname$ext);
			if (is.na(ext.pos)) {
				# insert at ultimate position
				ext.pos <- n;
			}
			if (ext.pos == 1) {
				fname$ext <- c(ext, fname$ext);
			} else {
				fname$ext <- c(fname$ext[1:(ext.pos-1)],
						ext, fname$ext[ext.pos:length(fname$ext)]);
			}
		}
	}

	return(fname);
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

tag <- function(x, ...) UseMethod("tag");

tag.file.name <- function(fname, tag=NULL, tag.pos=NULL, ext=NULL, ext.pos=NA) {
	as.character( insert(fname=fname, tag=tag, tag.pos=tag.pos, ext=ext, ext.pos=ext.pos) )
}

