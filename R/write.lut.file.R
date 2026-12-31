#' @keywords internal
write.lut.file <- function(refseq_vector) {

    lut.file <- tempfile()
    l=0
    r=1

    sink(file=lut.file)

    for (i in seq_along(refseq_vector)) {

	if (refseq_vector[i] != "-") # to do: define and use a gapchar variable
	    l = l + 1

	cat(paste(i, l, r, refseq_vector[i], sep='\t'), "\n")

	if (refseq_vector[i] != "-") # to do: define and use a gapchar variable
	    r = r + 1
    }

    sink(file=NULL)

    lut.file
}
