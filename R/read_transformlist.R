#' @title Read Transform List from ANTsR
#' @description Transform a transformlist from ANTsR into an object in R
#' 
#' @param transformlist Character vector of transform list
#' @param useOro Use \code{oro.nifti} (if \code{TRUE}) or ANTs
#' @return List of transforms: affine \code{.mat} files as
#' the list from \code{\link[R.matlab]{readMat}}, images as \code{nifti}
#' (or \code{antsImage}), and ITK text (\code{.txt}) and \code{.h5} files (e.g. \code{Composite.h5}
#' from \code{writeCompositeTransform = TRUE}) as \code{antsrTransform}.
#' The result can be passed back as a transform chain to
#' \code{\link{ants_apply_transforms}}.
#' @export
#' @importFrom R.matlab readMat
read_transformlist = function(transformlist, 
                              useOro = TRUE){
  endings = gsub("(.*)[.](.*$)", "\\2", transformlist)
  type = rep(NA, length = length(transformlist))
  type[ endings %in% 
          c("gz", ".gz",
            "nii", ".nii",
            "nii.gz", ".nii.gz")] = "image"
  type[ endings %in% 
          c("mat", ".mat",
            "txt", ".txt")] = "matrix"
  type[ endings %in% c("h5", "hdf5")] = "h5"
  stopifnot( !any(is.na(type)))
  
  trans = mapply(function(xx, tt) {
    if (tt %in% "matrix") {
      if (grepl("[.]txt$", xx)) {
        # ITK text transform: not a MATLAB file
        return(ANTsR::readAntsrTransform(xx))
      }
      return(R.matlab::readMat(xx))
    }
    if (tt %in% "h5") {
      return(ANTsR::readAntsrTransform(xx))
    }
    if (tt %in% "image") {
      if (useOro) {
        img = neurobase::readnii(xx,
                      drop_dim = FALSE)
      } else {
        img = antsImageRead(xx)
      }
      return(img)
    }        
  }, transformlist, type, 
  SIMPLIFY = FALSE)
  return(trans) 
}


#' @title Write Transform List for ANTsR
#' @description Write a list of transforms (e.g. from
#' \code{\link{read_transformlist}}) to temporary files
#' 
#' @param transformlist List of transform elements: affines from
#' \code{\link{read_transformlist}}, images, or \code{antsrTransform}s
#'
#' @return Character vector of filenames
#' @export
#' @importFrom R.matlab writeMat
#' @importFrom oro.nifti pixdim<-
write_transformlist = function(transformlist){
  if (inherits(transformlist, "antsrTransform") || 
      is.antsImage(transformlist) ||
      .is_readmat_affine(transformlist)) {
    transformlist = list(transformlist)
  }
  type = rep(NA, length = length(transformlist))
  for (i in seq_along(transformlist)) {
    xx = transformlist[[i]]
    if (is.nifti(xx) || is.antsImage(xx) || 
        inherits(xx, "niftiExtension")) {
      type[i] = "image"
    } else if (inherits(xx, "antsrTransform")) {
      type[i] = "antsrTransform"
    } else if (.is_readmat_affine(xx)) {
      type[i] = "matrix"
    }
  }
  stopifnot( !any(is.na(type)))
  
  trans = mapply(function(xx, tt){
    if (tt %in% "antsrTransform") {
      ext = if (xx@type %in% .linear_transform_types) ".mat" else ".h5"
      fname = tempfile(fileext = ext)
      ANTsR::writeAntsrTransform(xx, fname)
    }
    if (tt %in% "matrix") {
      fname = tempfile(fileext = ".txt")
      pname = grep("^(Affine|MatrixOffset)Transform[._](float|double)[._]",
                   names(xx), value = TRUE)[1]
      # e.g. AffineTransform.float.3.3 -> AffineTransform_float_3_3
      tname = gsub("[.]", "_", pname)
      
      hdr = c("#Insight Transform File V1.0", "#Transform 0", 
              paste0("Transform: ", tname))
      fmt = "%17.17f"
      params = paste0(sprintf(fmt, xx[[pname]]), 
                      collapse = " ")
      hdr = c(hdr, paste0("Parameters: ", params))
      fixed = paste0(sprintf(fmt, xx$fixed), 
                      collapse = " ")      
      hdr = c(hdr, paste0("FixedParameters: ", fixed))
      writeLines(text = hdr, sep = "\n", con = fname)
    }
    if (tt %in% "image") {
      fname = tempfile(fileext = ".nii.gz")
      if (is.antsImage(xx)) {
        antsImageWrite(image = xx, filename = fname)
      } else {
        pd = pixdim(xx)
        pd[ pd == 0] = 1
        pixdim(xx) = pd
        writenii(xx,
                 filename = fname,
                 drop_dim = FALSE,
                 dtype = FALSE)
      }
    }        
    return(fname)
  }, transformlist, type, SIMPLIFY = TRUE)
  names(trans) = NULL
  return(trans) 
}
