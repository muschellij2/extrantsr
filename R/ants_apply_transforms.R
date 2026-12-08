#' @name ants_apply_transforms-methods
#' @docType methods 
#' @aliases ants_apply_transforms 
#' @title Apply ANTs transforms to nifti images
#'
#' @description Wraps \code{\link[ANTsR]{antsApplyTransforms}} but allows for 
#' \code{\link[oro.nifti]{nifti}} objects from the \code{oro.nifti} package
#' @param fixed image defining domain into which the moving image is transformed.
#' @param moving image to be mapped to fixed space.
#' @param transformlist a single transform chain: a character vector of
#' transform filenames (e.g. \code{$fwdtransforms} from
#' \code{\link[ANTsR]{antsRegistration}}), an \code{antsrTransform}, a
#' displacement-field \code{antsImage} or \code{nifti}, or a list mixing
#' these (including the output of \code{\link{read_transformlist}}).
#' Objects are written to temporary files (linear transforms as \code{.mat},
#' other \code{antsrTransform}s as \code{.h5}, fields as \code{.nii.gz}),
#' so the default \code{whichtoinvert} treats them as the equivalent files.  The same chain is applied to every
#' image in \code{moving}; see \code{\link{apply_multi_reg}} for one chain
#' per image.  A list such as the output of \code{fitTransformToPairedPoints},
#' which holds forward and inverse transforms together, is an error: select
#' the transform to apply.
#' @param whichtoinvert logical vector, one per transform in
#' \code{transformlist}: \code{TRUE} inverts that (linear) transform.  The
#' default, \code{NA}, inverts only the affine of an
#' (affine \code{.mat}, displacement field) pair, i.e. the
#' \code{$invtransforms} of a deformable \code{\link[ANTsR]{antsRegistration}};
#' everything else, including an affine followed by a composite
#' (\code{.h5}) or another affine (\code{.mat}/\code{.txt}), is applied
#' forward.  This is the default of ANTsR after ANTsX/ANTsR#483; extrantsr
#' uses it with any ANTsR version.  After a linear-only registration the
#' \code{$invtransforms} is a single \code{.mat}, which this default does
#' not invert: pass \code{whichtoinvert = TRUE}.
#' @param ret_ants if \code{TRUE}, the returned object is an \code{antsImage},
#' as opposed to a \code{nifti}
#' @param ... Arguments to be passed to \code{\link[ANTsR]{antsApplyTransforms}}. 
#' @export 
#' @return Either \code{nifti} object or list of nifti objects
#' @seealso \code{\link[ANTsR]{antsApplyTransforms}} 
#' @import methods
#' @author John Muschelli \email{muschellij2@@gmail.com}  
setGeneric("ants_apply_transforms", function(fixed, moving, transformlist, ...)  {
  standardGeneric("ants_apply_transforms")
})

#' @rdname ants_apply_transforms-methods
#' @aliases ants_apply_transforms,ANY,list,ANY-method
#' @export
setMethod("ants_apply_transforms", 
          signature("ANY", "list", "ANY"), 
          function(fixed, moving, transformlist, ret_ants = FALSE, ...) { 
            fixed = check_ants(fixed)
            moving = check_ants(moving)
            res = lapply(moving, ants_apply_transforms, 
                         fixed = fixed, transformlist = transformlist,
                         ret_ants = ret_ants, ... = ...)
            rm(list = c("fixed", "moving"))
            for (i in 1:10) {
              gc();
            }            
            return(res)
          })

#' @rdname ants_apply_transforms-methods
#' @aliases ants_apply_transforms,ANY,character,ANY-method
#' @export
setMethod("ants_apply_transforms", 
          signature("ANY", "character", "ANY"), 
          function(fixed, moving, transformlist, ret_ants = FALSE, ...) { 
            fixed = check_ants(fixed)
            moving = check_ants(moving)
            if (length(moving) > 1) {
              res = lapply(moving, ants_apply_transforms, 
                           fixed = fixed, transformlist = transformlist,
                           ret_ants = ret_ants, ... = ...)
            } else {
              res = ants_apply_transforms(fixed = fixed, 
                                          moving = moving, 
                                          transformlist = transformlist,
                                          ret_ants = ret_ants, ... = ...)
            }
            rm(list = c("fixed", "moving"))
            for (i in 1:10) {
              gc();
            }            
            return(res)
          })


#' @rdname ants_apply_transforms-methods
#' @aliases ants_apply_transforms,ANY,ANY,"ANY"-method
#' @export
setMethod("ants_apply_transforms", 
          signature("ANY", "ANY", "ANY"), 
          function(fixed, moving, transformlist, ret_ants = FALSE,
                   whichtoinvert = NA, ...) { 
            
            fixed = check_ants(fixed)
            moving = check_ants(moving)
            # one transform chain: filenames, transform objects, or a mix;
            # objects are written to temporary files for ANTsR
            chain = .transform_chain_files(transformlist)
            on.exit(unlink(chain$temp), add = TRUE)
            transformlist = chain$files
            whichtoinvert = .resolve_whichtoinvert(whichtoinvert,
                                                   transformlist)
            ptype = pixeltype(moving)
            if (ptype %in% "unsigned char") {
              warning(paste0(
                "Moving had pixeltype unsigned char, cloning", 
                ", see https://github.com/ANTsX/ANTsRCore/issues/120")
              )
              moving = antsImageClone(
                moving, 
                out_pixeltype = "float")
            }
            moving_to_fixed = antsApplyTransforms(
              fixed = fixed, 
              moving = moving,
              transformlist = transformlist,
              whichtoinvert = whichtoinvert,
              ...)
            if (!is.antsImage(moving_to_fixed)) {
              warning("Output is not an antsImage object, results may be wrong")
            }
            if (!ret_ants) {
              moving_to_fixed = ants2oro(moving_to_fixed)
            }
            rm(list = c("fixed", "moving", "transformlist"))
            for (i in 1:10) {
              gc();
            }
            return(moving_to_fixed)            
          })
