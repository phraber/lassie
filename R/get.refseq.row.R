#' @keywords internal
get.refseq.row <- function(aas_aln, refseq_name, ignore_case=F) {

    if (is.null(refseq_name))
	return(NULL)

    # NB: the search below is a regex substring match, while the caller
    # set.refseq() guards with %in%, an exact match.  Take an exact,
    # unambiguous match first, so a name that is a prefix of another, or one
    # containing regex metacharacters, resolves the same way in both.
    exact.hits <- which(rownames(aas_aln) == refseq_name)

    if (length(exact.hits) == 1)
	return(exact.hits)

    name.hits <- grepl(refseq_name, rownames(aas_aln), ignore.case=ignore_case)
    n.matches <- length(which(name.hits))

    if (n.matches == 1) {

	return(which(name.hits))
    } else if (n.matches == 0) {

	if (ignore_case) { # prevent infinite regress
	    return(NULL)
	} else {
	    get.refseq.row(aas_aln, refseq_name, ignore_case=T)
	}

    } else {
	stop("lassie::get.refseq.row() ERROR: refseq_name found more than once in alignment.  To fix this, delete the extra entries.")
    }
}

