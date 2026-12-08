fixed = blob_image()
moving = blob_image(ctr = c(18, 15, 17), r = c(5, 7, 6))
tx = translation_tx()
txf = tx_file(tx)

test_that("ants_apply_transforms takes filenames as before", {
  out = ants_apply_transforms(fixed, fixed, txf, ret_ants = TRUE)
  expect_s4_class(out, "antsImage")
  # an ITK translation of +3 maps fixed points to moving points, so the
  # content moves by -3
  expect_equal(unname(center_of_mass(out)[1]),
               unname(center_of_mass(fixed)[1]) - 3, tolerance = 0.05)
  out_nii = ants_apply_transforms(fixed, fixed, txf)
  expect_s4_class(out_nii, "nifti")
})

test_that("ants_apply_transforms takes antsrTransform objects and mixed chains", {
  ref = ants_apply_transforms(fixed, fixed, txf, ret_ants = TRUE)
  expect_equal(max_abs_diff(
    ants_apply_transforms(fixed, fixed, tx, ret_ants = TRUE), ref), 0)
  expect_equal(max_abs_diff(
    ants_apply_transforms(fixed, fixed, list(tx), ret_ants = TRUE), ref), 0)

  ref2 = ants_apply_transforms(fixed, fixed, c(txf, txf), ret_ants = TRUE)
  mixed = ants_apply_transforms(fixed, fixed, list(txf, tx), ret_ants = TRUE)
  expect_equal(max_abs_diff(mixed, ref2), 0)

  # whichtoinvert applies to the object as to its file
  inv_file = ants_apply_transforms(fixed, fixed, txf, whichtoinvert = TRUE,
                                   ret_ants = TRUE)
  inv_obj = ants_apply_transforms(fixed, fixed, list(tx), whichtoinvert = TRUE,
                                  ret_ants = TRUE)
  expect_equal(max_abs_diff(inv_obj, inv_file), 0)
  expect_equal(unname(center_of_mass(inv_obj)[1]),
               unname(center_of_mass(fixed)[1]) + 3, tolerance = 0.05)
})

test_that("temporary transform files are removed", {
  before = list.files(tempdir())
  ants_apply_transforms(fixed, fixed, list(tx), ret_ants = TRUE)
  expect_setequal(list.files(tempdir()), before)
})

test_that("ants_apply_transforms rejects bundles and non-field images", {
  bundle = list(forwardTransform = tx, inverseTransform = translation_tx(-c(3, 0, 0)))
  expect_error(ants_apply_transforms(fixed, fixed, bundle), "select")
  expect_error(ants_apply_transforms(fixed, fixed, list(txf, bundle)), "select")
  # selecting one is fine
  expect_s4_class(
    ants_apply_transforms(fixed, fixed, bundle$forwardTransform, ret_ants = TRUE),
    "antsImage")
  # a scalar image is not a transform
  expect_error(ants_apply_transforms(fixed, fixed, list(fixed)),
               "displacement")
})

test_that("ret_ants is kept for several moving images", {
  res = ants_apply_transforms(fixed, list(fixed, moving), txf, ret_ants = TRUE)
  expect_length(res, 2)
  expect_true(all(vapply(res, ANTsR::is.antsImage, logical(1))))
  f1 = tempfile(fileext = ".nii.gz"); ANTsR::antsImageWrite(fixed, f1)
  f2 = tempfile(fileext = ".nii.gz"); ANTsR::antsImageWrite(moving, f2)
  res = ants_apply_transforms(fixed, c(f1, f2), txf, ret_ants = TRUE)
  expect_true(all(vapply(res, ANTsR::is.antsImage, logical(1))))
})

test_that("apply_multi_reg keeps a chain distinct from a list of chains", {
  left = translation_tx(c(3, 0, 0))
  right = translation_tx(c(-3, 0, 0))
  # one image, one chain given as a list of objects
  one = apply_multi_reg(fixed, list(left, right), fixed = fixed)
  expect_s4_class(one, "nifti")
  expect_equal(unname(center_of_mass(one)[1]),
               unname(center_of_mass(fixed)[1]), tolerance = 0.05)
  # two images, one chain each
  two = apply_multi_reg(list(fixed, fixed), list(left, list(right)),
                        fixed = fixed)
  expect_length(two, 2)
  com1 = unname(center_of_mass(two[[1]])[1])
  com2 = unname(center_of_mass(two[[2]])[1])
  expect_equal(com1, unname(center_of_mass(fixed)[1]) - 3, tolerance = 0.05)
  expect_equal(com2, unname(center_of_mass(fixed)[1]) + 3, tolerance = 0.05)
  # filename chains, as before
  two_f = apply_multi_reg(list(fixed, fixed),
                          list(txf, tx_file(right)), fixed = fixed)
  expect_equal(max_abs_diff(two_f[[1]], two[[1]]), 0)
  expect_equal(max_abs_diff(two_f[[2]], two[[2]]), 0)
})

test_that("SyN chains: files, fields, objects and read_transformlist agree", {
  reg = syn_registration(fixed, moving)
  expect_chain(reg$fwdtransforms, c("1Warp\\.nii\\.gz$", "0GenericAffine\\.mat$"))
  expect_chain(reg$invtransforms, c("0GenericAffine\\.mat$", "1InverseWarp\\.nii\\.gz$"))
  fwd = ants_apply_transforms(fixed, moving, reg$fwdtransforms, ret_ants = TRUE)
  inv = ants_apply_transforms(moving, fixed, reg$invtransforms,
                              whichtoinvert = c(TRUE, FALSE), ret_ants = TRUE)
  # the registration improves the match in both directions
  expect_lt(max_abs_diff(fwd, fixed), max_abs_diff(moving, fixed))
  expect_lt(max_abs_diff(inv, moving), max_abs_diff(fixed, moving))

  # warp as antsImage, affine as antsrTransform
  warp = ANTsR::antsImageRead(reg$fwdtransforms[1])
  aff = ANTsR::readAntsrTransform(reg$fwdtransforms[2])
  obj = ants_apply_transforms(fixed, moving, list(warp, aff), ret_ants = TRUE)
  expect_equal(max_abs_diff(obj, fwd), 0)
  # warp as a DisplacementFieldTransform (written as .h5)
  dtx = ANTsR::antsrTransformFromDisplacementField(warp)
  obj2 = ants_apply_transforms(fixed, moving, list(dtx, reg$fwdtransforms[2]),
                               ret_ants = TRUE)
  expect_equal(max_abs_diff(obj2, fwd), 0)

  # serialized lists from read_transformlist() round-trip
  rl = read_transformlist(reg$fwdtransforms)
  expect_equal(max_abs_diff(
    ants_apply_transforms(fixed, moving, rl, ret_ants = TRUE), fwd), 0,
    tolerance = 1e-4)
  # the inverse chain keeps its .mat, so the default whichtoinvert still
  # inverts the affine as it does for the files
  rli = read_transformlist(reg$invtransforms)
  inv_default = ants_apply_transforms(moving, fixed, reg$invtransforms,
                                      ret_ants = TRUE)
  expect_equal(max_abs_diff(inv_default, inv), 0)
  expect_equal(max_abs_diff(
    ants_apply_transforms(moving, fixed, rli, ret_ants = TRUE), inv), 0,
    tolerance = 1e-4)
  files = write_transformlist(rl)
  expect_type(files, "character")
  expect_true(all(file.exists(files)))
})

test_that("compose_transform_to_file takes object chains", {
  reg = syn_registration(fixed, moving)
  from_files = compose_transform_to_file(fixed, moving, reg$fwdtransforms)
  expect_type(from_files, "character")
  expect_true(file.exists(from_files))
  warp = ANTsR::antsImageRead(reg$fwdtransforms[1])
  aff = ANTsR::readAntsrTransform(reg$fwdtransforms[2])
  from_obj = compose_transform_to_file(fixed, moving, list(warp, aff))
  expect_equal(max_abs_diff(ANTsR::antsImageRead(from_obj),
                            ANTsR::antsImageRead(from_files)), 0)
  # the composed field reproduces the chain
  composed = ants_apply_transforms(fixed, moving, from_files, ret_ants = TRUE)
  chain = ants_apply_transforms(fixed, moving, reg$fwdtransforms, ret_ants = TRUE)
  expect_lt(max_abs_diff(composed, chain), 0.5)
  expect_error(compose_transform_to_file(fixed, moving), "needs to be set")
})

test_that("composite outputs are applied and read", {
  reg = syn_registration(fixed, moving, writeCompositeTransform = TRUE)
  expect_match(reg$fwdtransforms, "Composite\\.h5$")
  expect_match(reg$invtransforms, "InverseComposite\\.h5$")
  fwd = ants_apply_transforms(fixed, moving, reg$fwdtransforms, ret_ants = TRUE)
  expect_lt(max_abs_diff(fwd, fixed), max_abs_diff(moving, fixed))
  rl = read_transformlist(reg$fwdtransforms)
  expect_s4_class(rl[[1]], "antsrTransform")
  expect_equal(max_abs_diff(
    ants_apply_transforms(fixed, moving, rl, ret_ants = TRUE), fwd), 0)
})

test_that("ANTs failures are R errors", {
  bad = tempfile(fileext = ".mat")
  writeLines("not a transform", bad)
  expect_error(ants_apply_transforms(fixed, moving, bad))
  expect_error(ants_apply_transforms(fixed, moving, "/nonexistent/0GenericAffine.mat"),
               "does not exist")
  expect_error(compose_transform_to_file(fixed, moving, bad))
})

test_that("image_similarity works with and without masks", {
  v = image_similarity(fixed, moving, type = "MeanSquares")
  expect_true(is.numeric(v) && length(v) == 1 && is.finite(v))
  expect_equal(image_similarity(fixed, fixed, type = "MeanSquares"), 0)
  mask = ANTsR::getMask(fixed)
  vm = image_similarity(fixed, moving, image1_mask = mask, image2_mask = mask,
                        type = "MeanSquares")
  expect_true(is.finite(vm))
})

test_that("default whichtoinvert inverts only (affine, displacement field)", {
  expect_equal(.default_whichtoinvert("a.mat"), FALSE)
  expect_equal(.default_whichtoinvert(c("1Warp.nii.gz", "0GenericAffine.mat")),
               c(FALSE, FALSE))
  expect_equal(.default_whichtoinvert(c("0GenericAffine.mat", "1InverseWarp.nii.gz")),
               c(TRUE, FALSE))
  # an affine followed by another affine or a composite is applied forward
  # (ANTsR <= 0.7.0's own default inverted the first one)
  expect_equal(.default_whichtoinvert(c("a.mat", "init.txt")), c(FALSE, FALSE))
  expect_equal(.default_whichtoinvert(c("a.mat", "Composite.h5")), c(FALSE, FALSE))
  expect_equal(.default_whichtoinvert(c("a.mat", "b.mat", "w.nii.gz")),
               rep(FALSE, 3))
  expect_equal(.resolve_whichtoinvert(c(TRUE, TRUE), c("a.mat", "b.txt")),
               c(TRUE, TRUE))
  expect_equal(.resolve_whichtoinvert(NULL, c("a.mat", "w.nii")), c(TRUE, FALSE))
})

test_that("ants_apply_transforms uses the same default on any ANTsR", {
  fwd = ants_apply_transforms(fixed, fixed, c(txf, txf),
                              whichtoinvert = c(FALSE, FALSE), ret_ants = TRUE)
  # (affine .mat, affine .txt): forward
  txt = tx_file(tx, ".txt")
  out = ants_apply_transforms(fixed, fixed, c(txf, txt), ret_ants = TRUE)
  expect_equal(max_abs_diff(out, fwd), 0)
  # objects are written as .mat, so (object, .txt) behaves the same
  out_obj = ants_apply_transforms(fixed, fixed, list(tx, txt), ret_ants = TRUE)
  expect_equal(max_abs_diff(out_obj, fwd), 0)
  inv1 = ants_apply_transforms(fixed, fixed, c(txf, txt),
                               whichtoinvert = c(TRUE, FALSE), ret_ants = TRUE)
  expect_gt(max_abs_diff(inv1, fwd), 1)

  # (affine .mat, composite .h5): forward
  comp = syn_registration(fixed, moving, writeCompositeTransform = TRUE)
  chain = c(txf, comp$fwdtransforms)
  expect_equal(max_abs_diff(
    ants_apply_transforms(fixed, moving, chain, ret_ants = TRUE),
    ants_apply_transforms(fixed, moving, chain, whichtoinvert = c(FALSE, FALSE),
                          ret_ants = TRUE)), 0)

  # (affine .mat, displacement field): the affine is inverted, whether the
  # field is an image file or a DisplacementFieldTransform (.h5)
  reg = syn_registration(fixed, moving)
  inv_explicit = ants_apply_transforms(moving, fixed, reg$invtransforms,
                                       whichtoinvert = c(TRUE, FALSE),
                                       ret_ants = TRUE)
  expect_equal(max_abs_diff(
    ants_apply_transforms(moving, fixed, reg$invtransforms, ret_ants = TRUE),
    inv_explicit), 0)
  dtx = ANTsR::antsrTransformFromDisplacementField(
    ANTsR::antsImageRead(reg$invtransforms[2]))
  h5 = tx_file(dtx, ".h5")
  expect_true(.is_displacement_field_file(h5))
  expect_false(.is_displacement_field_file(comp$fwdtransforms))
  expect_equal(.default_whichtoinvert(c(reg$invtransforms[1], h5)), c(TRUE, FALSE))
  expect_lt(max_abs_diff(
    ants_apply_transforms(moving, fixed, list(reg$invtransforms[1], dtx),
                          ret_ants = TRUE),
    inv_explicit), 1e-3)

  # compose_transform_to_file uses the same default
  expect_equal(max_abs_diff(
    ANTsR::antsImageRead(compose_transform_to_file(fixed, fixed, c(txf, txt))),
    ANTsR::antsImageRead(compose_transform_to_file(
      fixed, fixed, c(txf, txt), whichtoinvert = c(FALSE, FALSE)))), 0)
})
