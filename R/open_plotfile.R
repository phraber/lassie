#' @keywords internal

# NB: `system(paste("open", f))` is macOS-only and interpolated the file name
# into a shell command unquoted.  utils::browseURL() uses the viewer
# configured for the platform and quotes its argument.  Opening anything at
# all is also wrong in a script, hence the interactive() test.
open_plotfile <- function(f) {

    if (!interactive() || !file.exists(f))
        return ( invisible(NULL) )

    invisible(try(utils::browseURL(normalizePath(f)), silent=TRUE))
}
