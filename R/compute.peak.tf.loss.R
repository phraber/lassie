#' @keywords internal
compute.peak.tf.loss <- function(tf_loss_matrix) {

    # NB: since R 4.0, class(matrix(...)) is c("matrix", "array"), so a
    # comparison against "matrix" is length 2 and, since R 4.2, using it as
    # a condition is an error.  Test with is.matrix() instead.
    if (is.null(tf_loss_matrix) ||
        !is.matrix(tf_loss_matrix) ||
        length(tf_loss_matrix) == 1)
        return ( NULL )

    peak_tf_loss <- apply(tf_loss_matrix, 1, max, na.rm=T)

    names(peak_tf_loss) <- rownames(tf_loss_matrix)

    return ( peak_tf_loss ) 
}
