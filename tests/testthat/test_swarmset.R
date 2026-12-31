context("swarmset")

test_that("gives expected results for selected sequences", {

    expect_equal(seqinr::read.fasta(lassie::export.fasta.swarmset(
        suppressMessages(lassie::swarmset(
	    lassie::swarmtools(tf_loss_cutoff=80,
		aas_file=system.file("extdata", "CH505-gp160.fasta", 
		    package="lassie")))), tempfile())),
        seqinr::read.fasta(system.file("extdata", "CH505-swarmset.fasta", 
            package="lassie")))
})
test_that("a single selected site gives a swarm", {

    # NB: concatamerize() and select.clones() both dropped a one-column
    # matrix to a vector, so this case failed with "argument is of length
    # zero" and then "subscript out of bounds".
    seqs <- c("0.0"="MRKPIH",
              "1.0"="MMKPIH", "1.1"="MMKPIH", "1.2"="MRKPIH", "1.3"="MRKPIH",
              "2.0"="MMKPIH", "2.1"="MMKPIH", "2.2"="MKKPIH", "2.3"="MKKPIH",
              "3.0"="MMKPIH", "3.1"="MMKPIH", "3.2"="MKKPIH", "3.3"="MKKPIH")

    test_aln <- matrix(unlist(sapply(seqs, strsplit, split="")),
                       nrow=length(seqs), byrow=TRUE)
    rownames(test_aln) <- names(seqs)

    A <- suppressMessages(lassie::swarmtools(aas_aln=test_aln,
                                            tf_loss_cutoff=80))

    expect_equal(nrow(A$selected_sites), 1)

    ss <- suppressMessages(lassie::swarmset(A))

    # the TF, plus one sequence for each of the two variants at that site
    expect_equal(names(which(ss$working_swarm$is_included)),
                 c("0.0", "1.0", "2.2"))
})
