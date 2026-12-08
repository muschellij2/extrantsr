#' @name apply_multi_reg-methods
#' @docType methods 
#' @aliases apply_multi_reg 
#' @title Check if antsImage or read in
#' @description Simple check to see if input is character, list, \code{nifti},
#' or class \code{antsImage}
#' @param infiles Input image files
#' @param transformlist For a list or character vector of \code{infiles},
#' a list with one transform chain per image (same length as
#' \code{infiles}).  For a single \code{antsImage} or \code{nifti},
#' one transform chain.  A chain is anything
#' \code{\link{ants_apply_transforms}} takes: a character vector of
#' filenames, an \code{antsrTransform}, a displacement-field image, or a
#' list mixing these.
#' @param fixed fixed image defining domain into which the infiles image 
#' is transformed
#' @param ... Arguments passed to \code{\link[ANTsR]{antsApplyTransforms}}
#' @export 
#' @return Object of class \code{\link[oro.nifti]{nifti}}
#' @seealso \code{\link[ANTsR]{antsApplyTransforms}} 
#' @import methods
#' @author John Muschelli \email{muschellij2@@gmail.com}  
setGeneric("apply_multi_reg", function(
  infiles,
  transformlist,
  fixed,
  ...)  {
  standardGeneric("apply_multi_reg")
})

#' @rdname apply_multi_reg-methods
#' @aliases apply_multi_reg,list,list-method
#' @export
setMethod("apply_multi_reg", 
          signature("list", "list"), 
          function(
            infiles,
            transformlist,
            fixed,
            ...) { 
            stopifnot(length(infiles) == length(transformlist))
            
            infiles = check_ants(infiles)
            fixed = check_ants(fixed)
            res = vector(mode = "list", length = length(infiles))
            for (ifile in seq_along(infiles)) {
              tlist = transformlist[[ifile]]
              files = infiles[[ifile]]
              r = ants_apply_transforms(fixed = fixed, 
                                        moving = files,
                                        transformlist = tlist,
                                        ...)
              res[[ifile]] = r 
            }
            
            return(res)
          })

#' @rdname apply_multi_reg-methods
#' @aliases apply_multi_reg,character,list-method
#' @export
setMethod("apply_multi_reg", 
          signature("character", "list"), 
          function(
            infiles,
            transformlist,
            fixed,
            ...) { 
            stopifnot(length(infiles) == length(transformlist))
            
            infiles = check_ants(infiles)
            fixed = check_ants(fixed)
            res = mapply(function(x, y){
              ants_apply_transforms(fixed = fixed, 
                                    moving = x,
                                    transformlist = y,
                                    ...)
            }, infiles, transformlist, SIMPLIFY = FALSE)
            
            return(res)
          })



#' @rdname apply_multi_reg-methods
#' @aliases apply_multi_reg,antsImage,ANY-method
#' @export
setMethod("apply_multi_reg", 
          signature("antsImage", "ANY"), 
          function(
            infiles,
            transformlist,
            fixed,
            ...) { 
            
            fixed = check_ants(fixed)
            res = ants_apply_transforms(fixed = fixed, 
                                        moving = infiles,
                                        transformlist = transformlist,
                                        ...)
            
            return(res)
          })

#' @rdname apply_multi_reg-methods
#' @aliases apply_multi_reg,nifti,ANY-method
#' @export
setMethod("apply_multi_reg", 
          signature("nifti", "ANY"), 
          function(
            infiles,
            transformlist,
            fixed,
            ...) { 
            
            fixed = check_ants(fixed)
            res = ants_apply_transforms(fixed = fixed, 
                                        moving = infiles,
                                        transformlist = transformlist,
                                        ...)
            
            return(res)
          })
