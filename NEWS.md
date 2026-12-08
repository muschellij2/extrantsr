# extrantsr (development version)

## Compatibility with ITKR 0.7.0, ANTsRCore 0.10.0 and ANTsR 0.7.0

Tested against ITKR 0.7.0, ANTsRCore 0.10.0 and ANTsR 0.7.0 (and still
against ITKR 0.6.3, ANTsRCore 0.8.6 and ANTsR 0.6.8).

### Transforms

* `ants_apply_transforms()`, `apply_multi_reg()` and
  `compose_transform_to_file()` take transform objects as well as
  filenames.
  * Accepted objects: `antsrTransform`s, displacement-field `antsImage` and
    `nifti` images, the output of `read_transformlist()`, and lists that
    mix these with filenames.
  * Objects are written to temporary files, which are removed afterwards.
  * A list that holds both forward and inverse transforms, such as the
    output of `fitTransformToPairedPoints()`, is an error: select the one
    to apply.
* For one moving image, `transformlist` is one chain. With several moving
  images, `apply_multi_reg()` takes one chain per image.
* `ants_apply_transforms()` and `compose_transform_to_file()` now apply the
  same `whichtoinvert` default whatever ANTsR version is installed.
  * Only an (affine `.mat`, displacement field) pair inverts its affine.
    This is the shape of a deformable registration's `$invtransforms`.
  * An affine followed by a composite (`.h5`) or by another affine
    (`.mat`/`.txt`) is now applied forward. ANTsR 0.7.0 and earlier
    inverted the first affine, and the default in ANTsX/ANTsR#483 does not.
  * After a linear-only registration, `$invtransforms` is a single `.mat`,
    which is not inverted by default: pass `whichtoinvert = TRUE`.
* `ants_apply_transforms()` keeps `ret_ants` when there are several moving
  images.
* `read_transformlist()` reads `.h5` and `.txt` transforms with
  `ANTsR::readAntsrTransform()`. Its output, and `write_transformlist()`'s
  input, can be passed to `ants_apply_transforms()`.
* `jacobian_image()` and the other `*_jacobian_image()` functions now take
  a registration chain such as `$fwdtransforms`, and use its warp.
  * A single field can also be given as a filename, an image or a
    `DisplacementFieldTransform`.
  * Composite and affine-only inputs give a clear error.

### Registration

* `registration()` keeps the `Composite.h5` and `InverseComposite.h5`
  transforms written with `writeCompositeTransform = TRUE`. Before, they
  were dropped and the call failed.
* `registration()`, `ants_regwrite()`, `apply_malf_regs()`,
  `malf_registration()`, `zscore_template()`, `oasis()` and `diff_self()`
  now state which transforms to invert. Before, two cases depended on
  ANTsR's guess:
  * The inverse of a linear-only registration (Rigid, Affine, Translation)
    was applied in the wrong direction.
  * An `other.init` `.txt` transform inverted the registration's own
    affine.
* `transformlist_from_outprefix()` gains `composite`, and treats
  `antsRegistrationSyN*[t|r|a]` as linear. With `force_registration =
  FALSE`, `registration()` now reuses cached linear and composite
  transforms instead of registering again.
* `malf_registration(inverted = TRUE)` with cached transforms applies the
  inverse chain to the template structures.
* `registration(skull_strip = TRUE)`, `ants_regwrite(skull_strip = TRUE)`
  and `oasis(skull_strip = TRUE)` build the brain mask from BET's brain
  image. Before, they read a `_mask` file that BET only writes with `-m`
  or `-B`.
* Masks applied to `other.files` are resampled to each image's grid.
  ANTsRCore 0.10.0 errors on a mask on a different grid.

### Other fixes

* `image_similarity()` no longer passes `NA` masks, which ANTsR 0.6.8 and
  later reject.
* `reg_zscore()`, `reg_whitestripe()` and `reg_flip_img()` work without a
  `mask`. Before, neurobase errored on `mask = NULL`.
* `reg_flip()` returns its result when `other.files` or `mask.outfile` is
  given. Before, it deleted `other.files` before returning it.
* `reg_*()` print `other.outfiles` only when `verbose = TRUE`.
* `zscore_template()`:
  * `probs` is now used.
  * `robust = FALSE` turns off windowing in template space too.
  * `...` is no longer passed to `robust_window()`.
* The `ortho2()` method for `antsImage` passes its arguments through to
  `neurobase::ortho2()` instead of repeating them, so it follows the
  installed neurobase. It still defaults to `add.orient = TRUE` and
  `useRaster = TRUE`.

### Infrastructure

* ITKR, ANTsRCore and ANTsR are installed from
  <https://antsx.r-universe.dev> (`Additional_repositories`), which has
  binaries for most platforms.
* The ubuntu-latest (release) check and the coverage job install FSL's
  `bet`, `fslmaths` and `fslswapdim` from FSL's conda channel, so the
  BET, `reg_flip()` and masked `reg_*()` tests run. These jobs set
  `EXTRANTSR_REQUIRE_FSL=true`, so those tests fail rather than skip if
  FSL is missing.
* New tests cover transform chains, registration outputs and inversion,
  and the `ants_regwrite()`, `zscore_template()`, `oasis()`,
  `reg_zscore()`, `reg_flip()` and `reg_whitestripe()` pipelines.
* Documentation is built with roxygen2 8.1.1. Links to other packages'
  topics have package anchors.
* Added a `NEWS.md` file to track changes to the package.

# extrantsr 3.10.0 (2024-05-23)

* Updated for functions that moved from ANTsRCore to ANTsR: they are now
  imported from ANTsR.
* Re-exports the magrittr pipe `%>%`.
* Added testthat tests, test coverage and GitHub Actions checks.
* `image_func()` names the function in its error, and `datatyper()`
  warnings are silenced.

# extrantsr 3.9.13.1 (2020-09-03)

* `ants2oro()` gains `dtype` and `reset_slope`, passed to `readnii()`.
* `ants_apply_transforms()` clones `unsigned char` moving images to
  `float` (ANTsX/ANTsRCore#120).
* `ortho2()` for `antsImage` updated.
* `local_quantile_img()` is faster (`run_gc = FALSE`).
* Fewer `gc()` calls in `registration()` and the Jacobian functions.

# extrantsr 3.9.13 (2020-05-19)

* Fixed `face_removal_mask()`.
* `malf()` and `image_func()` return a single image, not a list of one,
  for one input.
* `oro2ants()` removes its temporary file whenever `cleanup = TRUE`.

# extrantsr 3.9.12 (2019-10-23)

* Added `label_clusters()`, a wrapper for `labelClusters()`;
  `ants_bwlabel()` uses it.
* `check_ants()` and `check_nifti()` methods pass arguments through.
* `bias_correct()` handles the default N4 `mask` of newer ANTsRCore.

# extrantsr 3.9.11 (2019-08-26)

* Added `face_removal_mask()`.

# extrantsr 3.9.10 (2019-08-04)

* `remove_neck()` checks that FSL is installed.
* Updated the brain extraction vignette.

# extrantsr 3.9.9 (2019-07-03)

* `bias_correct()` works with ANTsRCore's new `n4BiasFieldCorrection()`.
* Added `finite_img()` for `antsImage`.
* Added an `ortho2()` method for `niftiImage`.

# extrantsr 3.9.8 (2019-05-27)

* Added `zero_pad()` for `antsImage`.
* Fixed `staple_img()` and updated `image_func()`.
* 3.9.8.1: fixed `other.outfiles` in `registration()`, and `tempants()`
  for `nifti` objects.

# extrantsr 3.9.7 (2019-03-08)

* Updated `ants_bwlabel()` and `compose_transform_to_file()`.

# extrantsr 3.9.6 (2018-11-18)

* `check_ants()` uses ANTsRCore's `check_ants()`.
* `transformlist_from_outprefix()` gains arguments; `malf_registration()`
  uses it and gains `rerun_registration`.
* `jacobian_image()` fixes.
* `resample_image()` lower-cases the interpolator name.
* `outprefix` directories are created if they do not exist.
* Added `reproducible_ants()`.
