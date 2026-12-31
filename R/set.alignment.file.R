#' Defines alignment file but does not read it, then call prep.aln.
#'
#' Reading the alignment file is done by prep.aln for control of excise.refseq status.
#'
#' @param S swarmtools object
#' @param f alignment file
#' @param pngs2o option to indicate whether or not to mark PNG Ns as O.
#' @param alignment_format Format of alignment file/s; must be one of these: \code{"fasta"}, \code{"clustal"}, \code{"phylip"}, \code{"msf"}, or \code{"mase"}.
#' @return swarmtools object with defined aas_aln, refseq_lut, and tf_loss if possible
#' @export
set.alignment.file <- function(S, f, pngs2o=NULL, 
                               alignment_format="fasta") {

    ### NB: May need to sanitize S and f
    if (class(S) != "swarmtools")
        stop("ERROR: Please pass a swarmtools object to set.alignment.file()")

    if (is.null(f))
	return ( S )

    if (!file.exists(f))
        stop(paste0("ERROR: Specified file '", f, "' does not exist."))

    # NB: test before assigning to S$aas_file, otherwise the comparison
    # below is always FALSE and the stale alignment is never discarded.
    if (is.null(S$aas_file) || f != S$aas_file) {
	S$aas_aln = NULL
	S$refseq_lut = NULL
    }

    S$aas_file = f

    if (!alignment_format %in% c("fasta", "clustal", "phylip", "msf", "mase"))
        stop("ERROR: Unsupported file format.")

    S$alignment_format = alignment_format

    if (!is.null(pngs2o))
	if (is.logical(pngs2o))
	    S$pngs2o = pngs2o

    S <- prep.aln(S)

    return ( S )
}
