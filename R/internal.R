## Set the default delimiter characters
.get.tag.char <- function(tag.char=getOption("tag.char")) {
	if (is.null(tag.char)) '_' else tag.char
}

## Set the default extension character
.get.ext.char <- function(ext.char=getOption("ext.char")) {
	if (is.null(ext.char)) "." else ext.char
}
