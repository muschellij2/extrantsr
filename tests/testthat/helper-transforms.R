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
  fsl = tryCatch(fslr::have.fsl(), error = function(e) FALSE)
  isTRUE(fsl)
}

# each element of x matches the pattern in the same position
expect_chain = function(x, patterns) {
  testthat::expect_length(x, length(patterns))
  testthat::expect_true(all(mapply(grepl, patterns, x)),
                        info = paste(basename(x), collapse = ", "))
}
