#' @docType methods
#' @rdname ortho2-methods
#' @aliases ortho2,antsImage,ANY,ANY-method
#' @title Orthographic Display, added options
#' @description Wrapper for of \code{neurobase}'s \code{\link[neurobase]{ortho2}} function 
#' to work with antsImages
#' @return NULL
#' @inheritParams neurobase::ortho2
#' @param x is an object of class \code{antsImage} (or \code{niftiImage}).
#' @param y is an object of class \code{antsImage} or similar for the
#' overlay.
#' @param pdim Pixel dimensions; by default the spacing of \code{x}.
#' @param ... other arguments passed to \code{\link[neurobase]{ortho2}}
#' (e.g. \code{xyz}, \code{col.y}, \code{zlim}, \code{mask}).  For an
#' \code{antsImage}, \code{add.orient} and \code{useRaster} default to
#' \code{TRUE}.  The arguments are not repeated here, so this method
#' follows the \code{ortho2} of the installed \pkg{neurobase}.
#' @note This will NOT do \code{\link{ants2oro}} to plot the image.  
#' If that is desired, users will have to do that before calling 
#' \code{ortho2}.
#' @export
#' @importFrom neurobase ortho2
setMethod("ortho2", 
          c(x = "antsImage", y = "ANY", pdim = "ANY"), 
          function(x, y = NULL, pdim = NULL, ...) {
            args = list(...)
            # defaults this method has always used
            if (is.null(args$add.orient)) {
              args$add.orient = TRUE
            }
            if (is.null(args$useRaster)) {
              args$useRaster = TRUE
            }
            if (is.null(pdim)) {
              pdim = c(1, antsGetSpacing(x))
            }
            x = as.array(x)
            if (!is.null(y) && is.antsImage(y)) {
              y = as.array(y)
            }
            do.call(neurobase::ortho2,
                    c(list(x = x, y = y, pdim = pdim), args))
          }
)

#' @export
#' @rdname ortho2-methods
#' @aliases ortho2,niftiImage,ANY,ANY-method
setMethod(
  "ortho2", 
  c(x = "niftiImage", y = "ANY", pdim = "ANY"),
  function(
    x, y = NULL,
    pdim = NULL,
    ...) {
    
    if (is.null(pdim)) {
      pdim = c(1, RNifti::pixdim(x))
      if (length(pdim) <= 3) {
        pdim = c(pdim, rep(1, 4 - length(pdim)))
      }
    }
    neurobase::ortho2(x = x, y = y, 
                      pdim = pdim, 
                      ... = ...)
  }
)
