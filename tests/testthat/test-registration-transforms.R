template = blob_image()
# native image: the template shifted by a known translation
shift_file = tx_file(translation_tx(c(3, 0, 0)))
native = ANTsR::antsApplyTransforms(template, template, shift_file)
template_file = tempfile(fileext = ".nii.gz")
ANTsR::antsImageWrite(template, template_file)
moving = blob_image(ctr = c(18, 15, 17), r = c(5, 7, 6))

run_registration = function(filename, ...) {
  registration(filename = filename, template.file = template,
               retimg = FALSE, outfile = tempfile(fileext = ".nii.gz"),
               verbose = FALSE, ...)
}

test_that("transformlist_from_outprefix predicts linear and composite outputs", {
  op = "/tmp/prefix_"
  syn = transformlist_from_outprefix(op, "SyN")
  expect_equal(syn$fwdtransforms, paste0(op, c("1Warp.nii.gz", "0GenericAffine.mat")))
  expect_equal(syn$invtransforms, paste0(op, c("0GenericAffine.mat", "1InverseWarp.nii.gz")))
  for (tt in c("Rigid", "Affine", "Translation", "antsRegistrationSyN[r]",
               "antsRegistrationSyNQuick[a]", "antsRegistrationSyNRepro[t]")) {
    lin = transformlist_from_outprefix(op, tt)
    expect_equal(lin$fwdtransforms, paste0(op, "0GenericAffine.mat"), info = tt)
    expect_equal(lin$invtransforms, paste0(op, "0GenericAffine.mat"), info = tt)
  }
  expect_length(transformlist_from_outprefix(op, "antsRegistrationSyNQuick[s]")$fwdtransforms, 2)
  comp = transformlist_from_outprefix(op, "SyN", composite = TRUE)
  expect_equal(comp$fwdtransforms, paste0(op, "Composite.h5"))
  expect_equal(comp$invtransforms, paste0(op, "InverseComposite.h5"))
})

test_that("registration predictions match antsRegistration outputs", {
  for (tt in c("SyN", "Rigid", "antsRegistrationSyNQuick[r]")) {
    op = tempfile()
    reg = ANTsR::antsRegistration(template, moving, typeofTransform = tt,
                                  outprefix = op)
    pred = transformlist_from_outprefix(op, tt)
    expect_equal(reg$fwdtransforms, pred$fwdtransforms, info = tt)
    expect_equal(reg$invtransforms, pred$invtransforms, info = tt)
  }
})

test_that("registration keeps the affine and warp chain", {
  reg = run_registration(moving, typeofTransform = "SyN")
  expect_chain(reg$fwdtransforms, c("1Warp\\.nii\\.gz$", "0GenericAffine\\.mat$"))
  expect_chain(reg$invtransforms, c("0GenericAffine\\.mat$", "1InverseWarp\\.nii\\.gz$"))
  expected = ANTsR::antsApplyTransforms(template, moving, reg$fwdtransforms,
                                        whichtoinvert = c(FALSE, FALSE))
  expect_equal(max_abs_diff(ANTsR::antsImageRead(reg$outfile), expected), 0)
})

test_that("registration keeps composite transforms", {
  reg = run_registration(moving, typeofTransform = "SyN",
                         writeCompositeTransform = TRUE)
  expect_match(reg$fwdtransforms, "Composite\\.h5$")
  expect_match(reg$invtransforms, "InverseComposite\\.h5$")
  expect_true(all(file.exists(c(reg$fwdtransforms, reg$invtransforms))))
  expected = ANTsR::antsApplyTransforms(template, moving, reg$fwdtransforms)
  expect_equal(max_abs_diff(ANTsR::antsImageRead(reg$outfile), expected), 0)
})

test_that("registration inverts a linear-only registration", {
  for (tt in c("Translation", "Rigid")) {
    reg = run_registration(native, typeofTransform = tt,
                           invert.file = template_file)
    inverted = ANTsR::antsImageRead(reg$inverted.outfiles)
    # the template brought into native space sits where native is
    expect_equal(unname(center_of_mass(inverted)),
                 unname(center_of_mass(native)), tolerance = 0.05, info = tt)
    registered = ANTsR::antsImageRead(reg$outfile)
    expect_equal(unname(center_of_mass(registered)),
                 unname(center_of_mass(template)), tolerance = 0.05, info = tt)
  }
})

test_that("registration inverts a SyN registration", {
  reg = run_registration(native, typeofTransform = "SyN",
                         invert.file = template_file)
  inverted = ANTsR::antsImageRead(reg$inverted.outfiles)
  expect_equal(unname(center_of_mass(inverted)),
               unname(center_of_mass(native)), tolerance = 0.1)
})

test_that("registration reuses cached linear and composite transforms", {
  for (args in list(list(typeofTransform = "Rigid"),
                    list(typeofTransform = "SyN", writeCompositeTransform = TRUE))) {
    op = tempfile()
    first = do.call(run_registration,
                    c(list(filename = moving, outprefix = op), args))
    files = unique(c(first$fwdtransforms, first$invtransforms))
    mtimes = file.mtime(files)
    Sys.sleep(1.1)
    second = do.call(run_registration,
                     c(list(filename = moving, outprefix = op,
                            force_registration = FALSE), args))
    expect_equal(second$fwdtransforms, first$fwdtransforms)
    expect_equal(second$invtransforms, first$invtransforms)
    # not registered again
    expect_equal(file.mtime(files), mtimes)
    expect_equal(max_abs_diff(ANTsR::antsImageRead(second$outfile),
                              ANTsR::antsImageRead(first$outfile)), 0)
  }
})

test_that("registration applies other.init forward", {
  # a Rigid registration and a .txt initial transform: ANTsR's default
  # whichtoinvert would invert the registration's .mat
  init_txt = tempfile(fileext = ".txt")
  ANTsR::writeAntsrTransform(translation_tx(c(0, 2, 0)), init_txt)
  other = tempfile(fileext = ".nii.gz")
  ANTsR::antsImageWrite(moving, other)
  other_out = tempfile(fileext = ".nii.gz")
  reg = run_registration(moving, typeofTransform = "Rigid",
                         other.files = other, other.outfiles = other_out,
                         other.init = list(init_txt))
  expected = ANTsR::antsApplyTransforms(
    template, moving, c(reg$fwdtransforms, init_txt),
    whichtoinvert = c(FALSE, FALSE))
  expect_equal(max_abs_diff(ANTsR::antsImageRead(other_out), expected), 0)
})

test_that("apply_malf_regs inverts linear registrations", {
  reg = run_registration(native, typeofTransform = "Translation")
  out = apply_malf_regs(infile = native, regs = list(reg),
                        template.structs = list(template), inverted = TRUE,
                        interpolator = "Linear", verbose = FALSE)
  expect_equal(unname(center_of_mass(out[[1]])),
               unname(center_of_mass(native)), tolerance = 0.05)
})

test_that("malf_registration: cached inverted run matches a fresh one", {
  op = tempfile()
  native_file = tempfile(fileext = ".nii.gz")
  ANTsR::antsImageWrite(native, native_file)
  struct_file = tempfile(fileext = ".nii.gz")
  ANTsR::antsImageWrite(template, struct_file)
  fresh_out = tempfile(fileext = ".nii.gz")
  fresh = malf_registration(
    infile = native_file, template.images = template_file,
    template.structs = struct_file, inverted = TRUE,
    typeofTransform = "Translation", interpolator = "Linear",
    outfiles = fresh_out, outprefix = op, verbose = FALSE)
  cached_out = tempfile(fileext = ".nii.gz")
  cached = malf_registration(
    infile = native_file, template.images = template_file,
    template.structs = struct_file, inverted = TRUE,
    typeofTransform = "Translation", interpolator = "Linear",
    outfiles = cached_out, outprefix = op, verbose = FALSE,
    rerun_registration = FALSE)
  a = ANTsR::antsImageRead(fresh_out)
  b = ANTsR::antsImageRead(cached_out)
  expect_equal(unname(center_of_mass(a)), unname(center_of_mass(native)),
               tolerance = 0.05)
  expect_lt(max_abs_diff(a, b), 1e-3)
})

test_that("jacobian_image takes chains, fields and displacement transforms", {
  reg = syn_registration(template, moving)
  from_chain = jacobian_image(template, transformlist = reg$fwdtransforms)
  from_warp = jacobian_image(template, transformlist = reg$fwdtransforms[1])
  expect_equal(max_abs_diff(from_chain$image, from_warp$image), 0)
  expect_match(from_chain$transformlist, "1Warp\\.nii\\.gz$")
  field = ANTsR::antsImageRead(reg$fwdtransforms[1])
  from_img = jacobian_image(template, transformlist = field)
  expect_equal(max_abs_diff(from_img$image, from_warp$image), 0)
  dtx = ANTsR::antsrTransformFromDisplacementField(field)
  from_tx = jacobian_image(template, transformlist = dtx)
  expect_lt(max_abs_diff(from_tx$image, from_warp$image), 1e-3)
  expect_error(suppressWarnings(
    jacobian_image(template, transformlist = reg$fwdtransforms[2])),
    "displacement field")
  comp = syn_registration(template, moving, writeCompositeTransform = TRUE)
  expect_error(
    suppressWarnings(jacobian_image(template, transformlist = comp$fwdtransforms)),
    "composite")
})

test_that("registration skull strips with BET and masks other grids", {
  skip_if_not(have_fsl(), "FSL not available")
  head = head_image()
  head_file = write_tmp(head)
  # other image on a coarser grid
  coarse = ANTsR::resampleImage(head, c(2, 2, 2), useVoxels = FALSE)
  coarse_file = write_tmp(coarse)
  coarse_out = nii_tmp()
  reg = quietly(registration(
    filename = head_file, template.file = head,
    skull_strip = TRUE, typeofTransform = "Rigid", bet.opts = "-f 0.5",
    other.files = coarse_file, other.outfiles = coarse_out,
    copy_origin = FALSE, interpolator = "Linear",
    retimg = FALSE, outfile = nii_tmp(), verbose = FALSE))
  expect_true(file.exists(reg$outfile))
  expect_true(file.exists(coarse_out))
  # the skull shell (intensity ~50) is removed, the white matter kept
  arr = as.array(head)
  skull = arr > 40 & arr < 60
  out = as.array(ANTsR::antsImageRead(reg$outfile))
  expect_lt(mean(out[skull]), 0.25 * mean(arr[skull]))
  expect_gt(mean(out[arr > 100]), 90)
  # the coarse image is masked by the resampled mask, then registered
  other = as.array(ANTsR::antsImageRead(coarse_out))
  expect_equal(dim(other), dim(head))
  expect_lt(mean(other[skull]), 0.5 * mean(arr[skull]))
})
