# README #

`filename` is an R package for managing file names. It supports conversions to and from character vectors.

### Dependencies ###

* R (>= 3.0)
* roxygen2 (>= 4.0, for building only)

### Build ###

Clone the repository, build the documentation with roxygen2, then install.

    $ git clone https://bitbucket.org/dshih/filename.git
    $ cd filename
    $ R

    R> library(roxygen2);
    R> roxygenize();
    R> quit();

    $ R CMD INSTALL .

### Usage ###

See `?filename`.

