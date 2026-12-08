# The legacy pipelines (ants_regwrite, zscore_template, oasis, reg_*) run on
# a small synthetic head.  The template is the head; the native image is
# the same head shifted, so mapping one into the other's space should land
# on it.
template = head_image()
template_file = write_tmp(template)
native = head_image(ctr = c(22, 19, 20), seed = 2)
native_file = write_tmp(native)
native_mask = ANTsR::getMask(native)
native_mask_file = write_tmp(native_mask)
com = function(x) unname(center_of_mass(check_ants(x)))
# WhiteStripe's default 2000 histogram breaks take ~45 s per image
ws_breaks = 200

test_that("ants_regwrite registers forward and brings labels back", {
  for (tt in c("Rigid", "SyN")) {
    native_label = nii_tmp()
    other_out = nii_tmp()
    out = nii_tmp()
    quietly(ants_regwrite(
      native_file, template.file = template_file, typeofTransform = tt,
      correct = FALSE, skull_strip = FALSE, retimg = FALSE, outfile = out,
      native.cereb = TRUE, atlas.file = template_file,
      native.fname = native_label,
      other.files = native_file, other.outfiles = other_out,
      verbose = FALSE))
    reg = ANTsR::antsImageRead(out)
    expect_equal(dim(reg), dim(template), info = tt)
    expect_equal(com(reg), com(template), tolerance = 0.05, info = tt)
    expect_equal(com(other_out), com(template), tolerance = 0.05, info = tt)
    # the template (as an atlas) mapped to native space sits on native
    expect_equal(com(native_label), com(native), tolerance = 0.05, info = tt)
  }
})

test_that("ants_regwrite returns a nifti and N3-corrects", {
  res = quietly(ants_regwrite(
    native_file, template.file = template_file, typeofTransform = "Rigid",
    correct = TRUE, skull_strip = FALSE, verbose = FALSE))
  expect_s4_class(res, "nifti")
  expect_equal(dim(res), dim(template))
})

test_that("ants_regwrite skull strips with BET", {
  skip_if_not(have_fsl(), "FSL not available")
  out = nii_tmp()
  quietly(ants_regwrite(
    native_file, template.file = template_file, typeofTransform = "Rigid",
    correct = FALSE, skull_strip = TRUE, bet.opts = "-f 0.5",
    retimg = FALSE, outfile = out, verbose = FALSE))
  reg = as.array(ANTsR::antsImageRead(out))
  # the skull shell (intensity ~50, between CSF and grey matter) is gone
  tarr = as.array(template)
  skull = tarr > 40 & tarr < 60
  expect_lt(mean(reg[skull]), 0.5 * mean(tarr[skull]))
  expect_gt(mean(reg[tarr > 100]), 90)
})

test_that("zscore_template z-scores in template and native space", {
  zero = ants2oro(template * 0)
  one = ants2oro(template * 0 + 1)
  for (tt in c("Rigid", "SyN")) {
    # with mean 0 and sd 1 the z-score is the registered image
    z_tmpl = quietly(zscore_template(
      native_file, template.file = template_file, mean.img = zero,
      sd.img = one, typeofTransform = tt, native = FALSE, robust = FALSE,
      verbose = FALSE))
    expect_equal(dim(z_tmpl), dim(template), info = tt)
    expect_equal(com(z_tmpl), com(template), tolerance = 0.05, info = tt)
    z_nat = quietly(zscore_template(
      native_file, template.file = template_file, mean.img = zero,
      sd.img = one, typeofTransform = tt, native = TRUE, robust = FALSE,
      verbose = FALSE))
    expect_equal(dim(z_nat), dim(native), info = tt)
    expect_equal(com(z_nat), com(native), tolerance = 0.1, info = tt)
  }
  # z-score against a mean/sd
  sd_img = ants2oro(template * 0 + 10)
  z = quietly(zscore_template(
    native_file, template.file = template_file, mean.img = ants2oro(template),
    sd.img = sd_img, typeofTransform = "Rigid", native = FALSE,
    robust = FALSE, verbose = FALSE))
  inside = as.array(template) > 0
  expect_lt(abs(stats::median(z[inside])), 1)
  # robust windowing uses probs
  zr = quietly(zscore_template(
    native_file, template.file = template_file, mean.img = zero,
    sd.img = one, typeofTransform = "Rigid", native = FALSE,
    probs = c(0, 0.5), verbose = FALSE))
  expect_lte(max(zr), stats::quantile(z_tmpl, 0.5) + 1e-3)
})

test_that("reg_zscore with and without a mask", {
  t1_out = nii_tmp()
  res = quietly(reg_zscore(native_file, template.file = template_file,
                           t1.outfile = t1_out, verbose = FALSE))
  expect_true(file.exists(t1_out))
  expect_equal(dim(res$t1), dim(native))
  # the z-scored image back in native space lines up with native
  expect_gt(stats::cor(c(res$t1), c(as.array(native))), 0.9)

  other_out = nii_tmp()
  mask_out = nii_tmp()
  skip_if_not(have_fsl(), "FSL not available")
  res = quietly(reg_zscore(
    native_file, template.file = template_file, mask = native_mask_file,
    mask.outfile = mask_out, other.files = native_file,
    other.outfiles = other_out, verbose = FALSE))
  expect_true(all(file.exists(c(other_out, mask_out))))
  inside = as.array(native_mask) > 0
  expect_true(all(res$t1[!inside] == 0))
  expect_equal(dim(res$other.files[[1]]), dim(native))

  # without registration: a plain z-score over the mask
  res = quietly(reg_zscore(native_file, register = FALSE, native = FALSE,
                           mask = native_mask_file, verbose = FALSE))
  expect_equal(mean(res$t1[inside]), 0, tolerance = 1e-4)
  expect_equal(stats::sd(res$t1[inside]), 1, tolerance = 1e-3)
})

test_that("reg_flip flips and returns to native space", {
  skip_if_not(have_fsl(), "FSL not available")
  res = quietly(reg_flip(native_file, register = FALSE, native = FALSE,
                         verbose = FALSE))
  arr = as.array(native)
  # a = "-x": left-right flip of the array
  expect_lt(max(abs(c(res$t1) - c(arr[dim(arr)[1]:1, , ]))), 1e-3)

  other_out = nii_tmp()
  mask_out = nii_tmp()
  res = quietly(reg_flip(
    native_file, template.file = template_file, mask = native_mask_file,
    mask.outfile = mask_out, other.files = native_file,
    other.outfiles = other_out, verbose = FALSE))
  expect_true(all(file.exists(c(other_out, mask_out))))
  expect_length(res$other.files, 1)
  expect_equal(dim(res$t1), dim(native))
})

test_that("reg_whitestripe normalizes T1, T2 and hybrid", {
  # without registration the white stripe has mean 0 and sd 1
  res = quietly(reg_whitestripe(
    t1 = native_file, t1.outfile = nii_tmp(), register = FALSE,
    native = FALSE, verbose = FALSE, breaks = ws_breaks))
  ws = quietly(WhiteStripe::whitestripe(check_nifti(native_file), type = "T1",
                                        breaks = ws_breaks, verbose = FALSE))
  expect_equal(mean(res$t1[ws$whitestripe.ind]), 0, tolerance = 1e-4)
  expect_equal(stats::sd(res$t1[ws$whitestripe.ind]), 1, tolerance = 1e-3)

  # registered, returned to native space, with the white stripe mask
  ws_out = nii_tmp()
  res = quietly(reg_whitestripe(
    t1 = native_file, t1.outfile = nii_tmp(), ws.outfile = ws_out,
    template.file = template_file, verbose = FALSE, breaks = ws_breaks))
  expect_true(file.exists(ws_out))
  expect_equal(dim(res$t1), dim(native))
  expect_equal(dim(res$mask.img), dim(native))
  expect_true(all(c(res$mask.img) %in% c(0, 1)))
  expect_gt(stats::cor(c(res$t1), c(as.array(native))), 0.8)

  for (type in c("T2", "hybrid")) {
    res = quietly(reg_whitestripe(
      t1 = native_file, t2 = native_file, t1.outfile = nii_tmp(),
      t2.outfile = nii_tmp(), type = type, template.file = template_file,
      verbose = FALSE, breaks = ws_breaks))
    expect_equal(res$ws.type, type)
    expect_equal(dim(res$t2), dim(native), info = type)
  }

  skip_if_not(have_fsl(), "FSL not available")
  other_out = nii_tmp()
  res = quietly(reg_whitestripe(
    t1 = native_file, t1.outfile = nii_tmp(), mask = native_mask_file,
    other.files = native_file, other.outfiles = other_out,
    template.file = template_file, verbose = FALSE, breaks = ws_breaks))
  expect_true(file.exists(other_out))
  expect_true(all(res$t1[as.array(native_mask) == 0] == 0))
})

test_that("oasis registers, masks other files and normalizes", {
  out = nii_tmp()
  other_out = nii_tmp()
  img = quietly(oasis(
    native_file, skull_strip = FALSE, correct = FALSE,
    template.file = template_file, outfile = out,
    other.files = native_file, other.outfiles = other_out,
    verbose = FALSE, breaks = ws_breaks))
  expect_s4_class(img, "nifti")
  expect_true(all(file.exists(c(out, other_out))))
  expect_equal(dim(img), dim(template))
  expect_equal(com(abs(img)), com(template), tolerance = 0.1)

  skip_if_not(have_fsl(), "FSL not available")
  ss_file = nii_tmp()
  # the other image is on a coarser grid than the T1 and its BET mask
  coarse_file = write_tmp(ANTsR::resampleImage(native, c(2, 2, 2)))
  img = quietly(oasis(
    native_file, skull_strip = TRUE, skull_stripfile = ss_file,
    correct = FALSE, template.file = template_file,
    other.files = coarse_file, other.outfiles = nii_tmp(),
    bet.opts = "-f 0.5", verbose = FALSE, breaks = ws_breaks))
  expect_true(file.exists(ss_file))
  expect_s4_class(img, "nifti")
})
