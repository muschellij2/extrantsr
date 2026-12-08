# The displacement field whose Jacobian is computed.
# createJacobianDeterminantImage() takes one displacement field (file or
# antsImage).  From a registration chain (e.g. c(Warp, GenericAffine)) the
# warp is used, as before, rather than failing on a chain of 2.
.jacobian_field = function(fixed, transformlist) {
  if (.is_transform_bundle(transformlist)) {
    stop("transformlist holds several transforms (",
         paste(names(transformlist), collapse = ", "),
         "); select the one to use, e.g. fit$forwardTransform")
  }
  if (is.list(transformlist) && !is.nifti(transformlist) &&
      length(transformlist) == 1) {
    transformlist = transformlist[[1]]
  }
  if (is.nifti(transformlist) || is.antsImage(transformlist)) {
    return(checkimg(transformlist))
  }
  if (inherits(transformlist, "antsrTransform")) {
    if (!identical(transformlist@type, "DisplacementFieldTransform")) {
      stop("Jacobian needs a displacement field; got a ",
           transformlist@type)
    }
    return(compose_transform_to_file(fixed, fixed,
                                     transformlist = list(transformlist)))
  }
  if (is.list(transformlist) &&
      all(vapply(transformlist, is.character, logical(1)))) {
    transformlist = unlist(transformlist)
  }
  if (!is.character(transformlist)) {
    stop("transformlist must be a displacement field (filename, image or ",
         "DisplacementFieldTransform) or a chain of transform filenames")
  }
  is_field = grepl("\\.(nii|nii\\.gz|nrrd|nhdr|mha|mhd)$", transformlist,
                   ignore.case = TRUE)
  if (sum(is_field) == 1) {
    return(transformlist[is_field])
  }
  if (sum(is_field) == 0) {
    stop("No displacement field image in transformlist (",
         paste(basename(transformlist), collapse = ", "), "); ",
         "a composite (.h5) or affine transform has no separate warp. ",
         "Register without writeCompositeTransform, or pass the warp")
  }
  stop("transformlist has ", sum(is_field), " displacement fields; ",
       "pass the one to use")
}

.get_transforms = function(
  fixed, 
  transformlist = NULL, 
  moving = NULL, 
  typeofTransform = "SyN", 
  interpolator = "Linear",
  ...) {
  fixed = check_ants(fixed)
  if (is.null(transformlist) && is.null(moving)) {
    stop("transformlist or moving must be specified")
  }
  if (!is.null(transformlist) && !is.null(moving)) {
    stop("Only one of transformlist or moving must be specified")
  }  
  if (!is.null(transformlist)) {
    if (is.character(transformlist)) {
      if (!any(grepl("arp", transformlist))) {
        warning("May not have any warp transformations")
      }
    }
    transformlist = .jacobian_field(fixed, transformlist)
  }
  
  if (!is.null(moving)) {
    outfile = tempfile(fileext = ".nii.gz")
    reg = registration(
      filename = moving,
      template.file = fixed, 
      typeofTransform = typeofTransform,
      outfile = outfile,
      interpolator = interpolator, retimg = FALSE, correct = FALSE,
      skull_strip = FALSE, remove.warp = FALSE,
      ...)
    transformlist = .jacobian_field(fixed, reg$fwdtransforms)
  }  
  L = list(fixed = fixed, 
           transformlist = transformlist)
  return(L)
}

.jacobian_image = function(
  fixed, 
  transformlist = NULL, 
  moving = NULL, 
  typeofTransform = "SyN", 
  doLog = FALSE, 
  geom = FALSE, 
  interpolator = "Linear",
  ...) {
  L = .get_transforms(fixed = fixed, 
                      transformlist = transformlist, 
                      moving = moving, 
                      typeofTransform = typeofTransform, ...)
  fixed = L$fixed
  transformlist = L$transformlist
  res = ANTsR::createJacobianDeterminantImage(
    domainImg = fixed,
    tx = transformlist,
    doLog = doLog,
    geom = geom)
  L = list(
    file = checkimg(res),
    image = res)
  L$transformlist = transformlist
  L$fixed = fixed
  return(L)
}


#' Image of the Determinant of the Jacobian
#'
#' @param fixed Fixed image in a registration
#' @param transformlist List of transformation of moving image to
#' fixed image.  Only one of \code{transformlist} or \code{moving}
#' should be specified.  The Jacobian is computed from its displacement
#' field: a chain such as \code{$fwdtransforms} of
#' \code{\link[ANTsR]{antsRegistration}} uses its warp (\code{Warp.nii.gz}); a
#' single field may be a filename, an \code{antsImage}/\code{nifti}, or a
#' \code{DisplacementFieldTransform} \code{antsrTransform}.  Composite
#' (\code{.h5}) and affine-only transforms have no separate warp and give
#' an error.
#' @param moving Image to transform into \code{fixed} space, if not 
#' done previously. Only one of \code{transformlist} or \code{moving} 
#' should be specified.
#' @param typeofTransform If registration not done previously,
#' then transform to use for transformation.  Should be non-linear.
#' @param ... additional arguments to pass to \code{\link{registration}}
#' 
#' @return An image of the determinant of the Jacobian, the
#' transform list, and the fixed image.
#' @export
#' @importFrom ANTsR createJacobianDeterminantImage
#' @examples 
#' library(extrantsr)
#' library(ANTsR)
#' library(methods)
#' fi<-antsImageRead( getANTsRData("r16") ,2)
#' mi<-antsImageRead( getANTsRData("r64") ,2)
#' fi<-resampleImage(fi,c(128,128),1,0)
#' mi<-resampleImage(mi,c(128,128),1,0)
#' jac = jacobian_image(fixed = fi, moving = mi, verbose = FALSE)
#' \dontrun{
#' mytx<-antsRegistration(fixed=fi , moving=mi, typeofTransform = c("SyN") )
#' jac<-createJacobianDeterminantImage(fi,mytx$fwdtransforms[[1]],1)
#' }
jacobian_image = function(
  fixed, 
  transformlist = NULL, 
  moving = NULL, 
  typeofTransform = "SyN", ...) {
  L = .jacobian_image(
    fixed = fixed, 
    transformlist = transformlist, 
    moving = moving, 
    typeofTransform = typeofTransform, 
    doLog = FALSE,
    geom = FALSE, 
    ...)
  return(L)
}

#' @rdname jacobian_image
#' @export
log_jacobian_image = function(
  fixed, 
  transformlist = NULL, 
  moving = NULL, 
  typeofTransform = "SyN", ...) {
  L = .jacobian_image(
    fixed = fixed, 
    transformlist = transformlist, 
    moving = moving, 
    typeofTransform = typeofTransform, 
    doLog = TRUE,
    geom = FALSE, 
    ...)
  return(L)
}

#' @rdname jacobian_image
#' @export
geom_jacobian_image = function(
  fixed, 
  transformlist = NULL, 
  moving = NULL, 
  typeofTransform = "SyN", ...) {
  L = .jacobian_image(
    fixed = fixed, 
    transformlist = transformlist, 
    moving = moving, 
    typeofTransform = typeofTransform, 
    doLog = FALSE,
    geom = TRUE, 
    ...)
  return(L)
}

#' @rdname jacobian_image
#' @export
log_geom_jacobian_image = function(
  fixed, 
  transformlist = NULL, 
  moving = NULL, 
  typeofTransform = "SyN", ...) {
  L = .jacobian_image(
    fixed = fixed, 
    transformlist = transformlist, 
    moving = moving, 
    typeofTransform = typeofTransform, 
    doLog = TRUE,
    geom = TRUE, 
    ...)
  return(L)
}
