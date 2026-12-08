# Internal helpers for transform chains passed to ANTsR.
#
# A "chain" is the set of transforms applied to one image: a character
# vector of filenames, a single transform object, or a list that mixes
# filenames and objects.  It is distinct from a list of chains (one per
# image), which only apply_multi_reg() takes.

# ANTsR linear transform types that ITK can store in a .mat file
.linear_transform_types = c(
  "AffineTransform", "CenteredAffineTransform",
  "Euler2DTransform", "Euler3DTransform",
  "CenteredEuler3DTransform", "Rigid2DTransform", "Rigid3DTransform",
  "CenteredRigid2DTransform", "Similarity2DTransform",
  "Similarity3DTransform", "CenteredSimilarity2DTransform",
  "QuaternionRigidTransform", "VersorRigid3DTransform",
  "ScaleVersor3DTransform", "ScaleSkewVersor3DTransform",
  "MatrixOffsetTransformBase", "TranslationTransform"
)

# Output of ANTsR::fitTransformToPairedPoints() and friends, which hold the
# forward, inverse and intermediate transforms together.
.is_transform_bundle = function(x) {
  is.list(x) && !is.null(names(x)) &&
    any(c("forwardTransform", "inverseTransform") %in% names(x))
}

# An affine read by read_transformlist() (R.matlab::readMat of a .mat file)
.is_readmat_affine = function(x) {
  is.list(x) && !is.null(names(x)) &&
    any(grepl("^(Affine|MatrixOffset)Transform[._](float|double)[._]",
              names(x))) &&
    "fixed" %in% names(x)
}

.readmat_to_antsrTransform = function(x) {
  pname = grep("^(Affine|MatrixOffset)Transform[._](float|double)[._]",
               names(x), value = TRUE)[1]
  parts = strsplit(pname, "[._]")[[1]]
  precision = parts[2]
  dimension = as.integer(parts[3])
  ANTsR::createAntsrTransform(
    type = "AffineTransform",
    precision = precision,
    dimension = dimension,
    parameters = as.numeric(x[[pname]]),
    fixed.parameters = as.numeric(x$fixed))
}

# Turn one transform chain into a character vector of filenames that
# ANTsR::antsApplyTransforms() accepts.  Objects are written to temporary
# files with the extensions ANTsR uses for them, so the default
# whichtoinvert (.default_whichtoinvert) sees the same pattern as for the
# equivalent files:
#   * linear antsrTransform (and affines from read_transformlist()) -> .mat
#   * other antsrTransform (e.g. DisplacementFieldTransform)       -> .h5
#   * displacement-field antsImage / nifti                         -> .nii.gz
# Returns list(files, temp) where temp are the files written here.
.transform_chain_files = function(transformlist) {
  if (is.null(transformlist) || length(transformlist) == 0) {
    stop("transformlist is empty")
  }
  if (.is_transform_bundle(transformlist)) {
    stop("transformlist holds several transforms (",
         paste(names(transformlist), collapse = ", "),
         "), e.g. from fitTransformToPairedPoints(); select the one to ",
         "apply, e.g. transformlist = fit$forwardTransform")
  }
  if (is.character(transformlist)) {
    return(list(files = unname(transformlist), temp = character(0)))
  }
  if (is.antsImage(transformlist) || is.nifti(transformlist) ||
      inherits(transformlist, "antsrTransform") ||
      .is_readmat_affine(transformlist)) {
    transformlist = list(transformlist)
  }
  if (!is.list(transformlist)) {
    stop("transformlist must be a character vector of filenames, an ",
         "antsrTransform, a displacement-field image, or a list of these")
  }
  files = character(0)
  temp = character(0)
  for (i in seq_along(transformlist)) {
    tx = transformlist[[i]]
    if (is.character(tx)) {
      files = c(files, unname(tx))
      next
    }
    if (.is_transform_bundle(tx)) {
      stop("transformlist[[", i, "]] holds several transforms (",
           paste(names(tx), collapse = ", "),
           "); select the one to apply, e.g. fit$forwardTransform")
    }
    if (.is_readmat_affine(tx)) {
      tx = .readmat_to_antsrTransform(tx)
    }
    if (is.nifti(tx)) {
      tx = check_ants(tx)
    }
    if (is.antsImage(tx)) {
      if (tx@components != tx@dimension) {
        stop("transformlist[[", i, "]] is an image with ", tx@components,
             " component(s) in ", tx@dimension, "D; only displacement ",
             "fields (components == dimension) can be transforms")
      }
      f = tempfile(fileext = ".nii.gz")
      antsImageWrite(tx, f)
    } else if (inherits(tx, "antsrTransform")) {
      ext = if (tx@type %in% .linear_transform_types) ".mat" else ".h5"
      f = tempfile(fileext = ext)
      ANTsR::writeAntsrTransform(tx, f)
    } else {
      stop("transformlist[[", i, "]] must be a filename, an antsrTransform",
           " or a displacement-field image, not ",
           paste(class(tx), collapse = "/"))
    }
    files = c(files, f)
    temp = c(temp, f)
  }
  list(files = files, temp = temp)
}

# whichtoinvert for transforms that extrantsr took from antsRegistration()
# output, where the caller knows the direction.  A forward chain
# ($fwdtransforms) is never inverted.  An inverse chain ($invtransforms)
# inverts its affine (.mat/.txt) files; its warps (InverseWarp.nii.gz) and
# composites (InverseComposite.h5) are already inverse.
.reg_whichtoinvert = function(transformlist, inverse = FALSE) {
  if (!inverse) {
    return(rep(FALSE, length(transformlist)))
  }
  grepl("\\.(mat|txt)$", transformlist)
}

# Whether a transform file is a displacement field: an image file, or a
# transform file (e.g. .h5) holding a DisplacementFieldTransform.  The same
# test as ANTsR's (ANTsX/ANTsR#483); an unreadable file is not a field.
.is_displacement_field_file = function(file) {
  if (grepl("\\.(nii|nii\\.gz|nrrd|nhdr|mha|mhd)$", file, ignore.case = TRUE)) {
    return(TRUE)
  }
  if (!file.exists(file)) {
    return(FALSE)
  }
  tx = tryCatch(suppressWarnings(ANTsR::readAntsrTransform(file)),
                error = function(e) NULL)
  !is.null(tx) && identical(tx@type, "DisplacementFieldTransform")
}

# Default whichtoinvert for a chain of filenames when the caller gives none.
# Only an (affine .mat, displacement field) pair -- the shape of
# antsRegistration()'s $invtransforms -- inverts its affine.  An affine
# followed by a composite (.h5) or another affine (.mat/.txt) is applied
# forward.  This is the rule of ANTsX/ANTsR#483; ANTsR 0.7.0 and earlier
# inverted the first .mat of any 2-chain whose second element is not .mat,
# so (affine.mat, Composite.h5) and (affine.mat, init.txt) were inverted.
# Using it here keeps extrantsr's results the same on either ANTsR.
.default_whichtoinvert = function(files) {
  if (length(files) == 2 && grepl("\\.mat$", files[1]) &&
      .is_displacement_field_file(files[2])) {
    return(c(TRUE, FALSE))
  }
  rep(FALSE, length(files))
}

# whichtoinvert given by a caller, or the default for these files
.resolve_whichtoinvert = function(whichtoinvert, files) {
  if (is.null(whichtoinvert) || all(is.na(whichtoinvert))) {
    return(.default_whichtoinvert(files))
  }
  whichtoinvert
}

# antsRegistration() output files kept by registration(): affine,
# warp/inverse warp and (with writeCompositeTransform = TRUE) composite
# transforms.  "Generic|Warp" alone dropped Composite.h5/InverseComposite.h5.
.reg_transform_regex = "Generic|Warp|Composite\\.h5$"

# Brain mask from FSL BET, on the grid of `filename`.  fslbet() writes
# `outfile` plus the FSL image extension; the brain is non-zero inside the
# mask (bet.opts need not include -m).
.bet_mask = function(filename, bet.opts, betcmd) {
  bet_file = tempfile()
  fslbet(
    infile = filename,
    outfile = bet_file,
    opts = bet.opts,
    betcmd = betcmd,
    retimg = FALSE
  )
  bet_file = Sys.glob(paste0(bet_file, ".nii*"))
  if (length(bet_file) != 1) {
    stop("BET did not write a brain image")
  }
  brain = antsImageRead(bet_file[1], 3)
  arr = as.array(brain) != 0
  mask = as.antsImage(array(as.numeric(arr), dim = dim(arr)),
                      reference = brain)
  mask
}

# maskImage(), resampling the mask (nearest neighbor) when it is not on the
# image's grid: ANTsR/ANTsRCore >= 0.10.0 errors on a mask whose grid does not
# match, where older versions read outside the image.
.mask_on_grid = function(img, mask) {
  if (!ANTsR::antsImagePhysicalSpaceConsistency(img, mask)) {
    mask = resampleImageToTarget(mask, img, interpType = "nearestNeighbor")
  }
  maskImage(img, mask)
}
