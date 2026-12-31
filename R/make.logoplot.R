#' @keywords internal
make.logoplot <- function(selected_sites, working_swarm, included, 
    prefix=prefix, 
    dotify=T, hide_xlabels=F, 
    stack_width=18,
    stacks_per_line=NULL,
    aspect_ratio=1.5, 
    y_label=NULL,
    show_sample_size=F,
#    sequence_multiplicity=NULL,
    logo_format="pdf", 
    color_option = color_option) {

    my_region <- ''

    if (!logo_format %in% c('png', 'png_print', 'eps', 'pdf', 'svg', 'jpeg'))
	stop('ERROR in make.logoplot(): Invalid logo_format value')

    # NB: system.file() returns "" when the file is absent, so the result is
    # never NULL and wrapping it in try() only hid that.  Test for "" and
    # fall back to an installed weblogo.
    my.weblogo <- system.file("python/weblogo-3.4-modified", "weblogo",
	package="lassie")

    if (!nzchar(my.weblogo) || !file.exists(my.weblogo))
	my.weblogo = Sys.which("weblogo")

    if (!nzchar(my.weblogo)) {
        message("ERROR: Cannot find 'weblogo' - please confirm that it is installed on this system.")
	return ( NULL )
    }

    # The bundled weblogo needs Ghostscript for the raster and pdf formats,
    # and reports its absence on stderr without a non-zero exit status.
    if (logo_format %in% c('png', 'png_print', 'pdf', 'jpeg') &&
	!nzchar(Sys.which("gs")))
	message(paste("NOTE: Ghostscript ('gs') was not found, so weblogo",
	    "cannot write", logo_format, "output.  Install Ghostscript, or",
	    "pass logo_format='eps' or 'svg'."))

    # x-axis labels
    site_string <- paste(gsub("^[A-Za-z-]", "", rownames(selected_sites)), 
	collapse=",")

    if (is.null(stacks_per_line))
        stacks_per_line = nrow(selected_sites)

    if (hide_xlabels)
	site_string <- gsub(" ", "", seqinr::c2s(rep(",", -1+nrow(selected_sites))))

#last_field <- length(unlist(strsplit(prefix, "[/]")))
#tail_of_results_prefix <- unlist(strsplit(prefix, "[/]"))[[last_field]]

#    logo_prefix <- paste0(prefix, "percentTFloss-", 
#	nrow(selected_sites), "sites-", 
#	length(which(working_swarm$is_included)), "clones")

    file_suffix = gsub("_print$", "", logo_format)
    out_file = tempfile(pattern=prefix, 
	  fileext=paste0('.', file_suffix))

    fasta_file = tempfile(pattern=prefix, fileext='.fasta')

    if (dotify) {

        write.fasta.file(fasta_file, 
	    working_swarm$dotseq_concatamer[included])#,
#	    multiplicity=sequence_multiplicity)
    } else {

        write.fasta.file(fasta_file, 
	    working_swarm$seq_concatamer[included])#, 
#	    multiplicity=sequence_multiplicity)
    }

    ylab_string = ifelse(is.null(y_label), " --ylabel 'proportion'", 
	paste0(" --ylabel '", y_label, "'"))

    fine_print = ""

    # NB: the two branches that used to be here passed identical arguments;
    # site_string is already adjusted for hide_xlabels above.
    weblogo_args <- c(
	" --alphabet 'ACDEFGHIKLMNOPQRSTUVWYBJZX*-#.'",
	" --scale-width NO",
	" --stack-width ", stack_width,
	" --aspect-ratio ", aspect_ratio,
	" --composition 'none'",
	" --units 'probability'",
	" --errorbars NO --reverse-stacks NO",
	" --fineprint '", fine_print, "'",
	" --format ", logo_format,
	" --stacks-per-line ", stacks_per_line,
	ylab_string,
	" --xlabel ''",
	" --annotate '", site_string, "'", color_option)
# TO DO: Pass xlabel and ylabel values

    weblogo_stderr <- tempfile(fileext='.log')

    result <- suppressWarnings(try(system2(my.weblogo, args=weblogo_args,
	stdin = fasta_file, stdout = out_file, stderr = weblogo_stderr),
	silent=TRUE))

    # NB: result used to come from try() and was compared against 0, so a
    # failure was reported as a try-error object and an empty output file
    # was returned as if it were a logo.  weblogo can also fail while
    # exiting 0 (e.g. no Ghostscript), hence the file size test.
    weblogo_said <- if (file.exists(weblogo_stderr))
	paste(readLines(weblogo_stderr, warn=FALSE), collapse="\n") else ""

    if (inherits(result, "try-error") || !identical(as.integer(result), 0L) ||
	!file.exists(out_file) || file.size(out_file) == 0) {

	message(paste0("ERROR in make.logoplot(): weblogo failed",
	    if (nzchar(weblogo_said)) paste0(":\n", weblogo_said) else "."))

	return ( NULL )
    }


    return ( out_file )
}
