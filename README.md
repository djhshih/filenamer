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

    R> library(roxygen2)
    R> roxygenize()
    R> quit()

    $ R CMD INSTALL .

### Usage ###

We can create a `filename` object by conversion from a `character` vector.

    f <- as.filename("cars.txt")

Alternatively, we can use the `filename` constructor, which by default
apply a date stamp (when the object is created).

    f <- filename("cars", ext="txt")
		print(as.character(f))
		## [1] "cars_2014-06-06.txt"

We can also add time stamping, or turn off the stamping completely.

    # Set option to enable date-time stamping
    options(timestamp=2)
    f <- filename("cars", ext="txt")
    print(as.character(f))
    ## [1] "cars_2014-06-06T235714.txt"
    
    # Set option to disable stamping
    options(timestamp=0)
    f <- filename("cars", ext="txt")
    print(as.character(f))
    ## [1] "cars.txt"

We can manage the `filename` using `insert`.

    # Insert a tag
    g <- insert(f, tag="norm")
    print(as.character(g))
    ## [1] "cars_norm.txt"
    
    # Replace the extension
    g <- insert(f, ext="csv", replace=TRUE)
    print(as.charater(g))
    ## [1] "cars.csv"
    
We can also use the `tag` function for `insert` + `as.character`.

    data(cars)
    # Plot to file: cars.pdf
    pdf(tag(f, ext="pdf", replace=TRUE))
    plot(dist ~ speed, cars)
    dev.off()

See `?filename`.

