# Small synthetic images and transforms for the transform tests

blob_image = function(ctr = c(16, 16, 16), r = c(4, 8, 6), n = 32) {
  g = as.matrix(expand.grid(seq_len(n), seq_len(n), seq_len(n)))
  d = sweep(g, 2, ctr)
  v = exp(-rowSums(sweep(d, 2, r, "/")^2))
  ANTsR::as.antsImage(array(100 * v, rep(n, 3)))
}

# intensity-weighted centre of mass, in voxels
center_of_mass = function(img) {
  a = as.array(img)
  g = as.matrix(expand.grid(lapply(dim(a), seq_len)))
  colSums(g * c(a)) / sum(a)
}

translation_tx = function(shift = c(3, 0, 0)) {
  ANTsR::createAntsrTransform(
    type = "AffineTransform", dimension = 3, translation = shift)
}

tx_file = function(tx, ext = ".mat") {
  f = tempfile(fileext = ext)
  ANTsR::writeAntsrTransform(tx, f)
  f
}

max_abs_diff = function(a, b) {
  max(abs(as.array(a) - as.array(b)))
}

# one small SyN registration shared by the tests in a file
syn_registration = function(fixed, moving, ...) {
  Sys.setenv(ANTS_RANDOM_SEED = 1)
  ANTsR::antsRegistration(
    fixed = fixed, moving = moving, typeofTransform = "SyN",
    outprefix = tempfile(), ...)
}

have_fsl = function() {
  fsl = isTRUE(tryCatch(fslr::have.fsl(), error = function(e) FALSE))
  # CI jobs that install FSL set this, so the FSL tests cannot silently skip
  if (!fsl && identical(Sys.getenv("EXTRANTSR_REQUIRE_FSL"), "true")) {
    stop("EXTRANTSR_REQUIRE_FSL is set but FSL was not found (FSLDIR = '",
         Sys.getenv("FSLDIR"), "')")
  }
  fsl
}

# each element of x matches the pattern in the same position
expect_chain = function(x, patterns) {
  testthat::expect_length(x, length(patterns))
  testthat::expect_true(all(mapply(grepl, patterns, x)),
                        info = paste(basename(x), collapse = ", "))
}

# A synthetic head: white matter, grey matter, CSF and skull shells with
# noise, so registration, BET and WhiteStripe have something to work on
head_image = function(n = 40, ctr = rep(n / 2, 3), noise = 3, seed = 1) {
  set.seed(seed)
  g = as.matrix(expand.grid(seq_len(n), seq_len(n), seq_len(n)))
  d = sweep(g, 2, ctr)
  rad = sqrt(rowSums(sweep(d, 2, c(14, 16, 13), "/")^2))
  v = ifelse(rad < 0.55, 110, ifelse(rad < 0.75, 75,
             ifelse(rad < 0.85, 30, ifelse(rad < 1, 50, 0))))
  v = v + ifelse(v > 0, stats::rnorm(length(v), sd = noise), 0)
  v[v < 0] = 0
  ANTsR::as.antsImage(array(v, rep(n, 3)))
}

write_tmp = function(img) {
  f = tempfile(fileext = ".nii.gz")
  if (inherits(img, "nifti")) {
    neurobase::writenii(img, f)
  } else {
    ANTsR::antsImageWrite(img, f)
  }
  f
}

nii_tmp = function() tempfile(fileext = ".nii.gz")

# drop pipeline chatter (BET, WhiteStripe and ANTs print)
quietly = function(expr) {
  utils::capture.output(res <- suppressMessages(suppressWarnings(expr)))
  res
}
