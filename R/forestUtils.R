#' Render a Forest Plot
#'
#' Draws a forest plot via `meta::forest()` from a prebuilt argument list
#' (such as from `buildForestArgs()`, `buildSubgroupForestArgs()`,
#' `buildCumulativeForestArgs()`, or `buildLeaveOneOutForestArgs()`).
#'
#' @param args A named list of arguments for `meta::forest()`, or `NULL` when
#'   the underlying model is unavailable.
#' @return `TRUE` if the plot was rendered, `FALSE` if `args` is `NULL`.
#' @noRd
renderForest <- function(args) {
  if (is.null(args)) {
    return(FALSE)
  }

  do.call(meta::forest, args)

  TRUE
}


#' Build Shared Forest Plot Arguments
#'
#' Generic helper that builds the shared argument list for `meta::forest()` and
#' `meta::forest_dims()`. Reusable across all meta-analysis classes.
#'
#' Analysis-specific builders (e.g. `buildContForestArgs`) should call this
#' after injecting any type-specific arguments into `...`.
#'
#' @param model A `meta` object (e.g., from `meta::metacont`).
#' @param options A Jamovi options object with forest-related fields.
#' @param sortKey Precomputed sort key from `prepareForestSortKey()`.
#' @param ... Extra arguments forwarded to `meta::forest()` /
#'   `meta::forest_dims()`.
#' @return A named list of arguments for `meta::forest()` /
#'   `meta::forest_dims()`, or `NULL` if `model` is `NULL`.
#' @noRd
buildForestArgs <- function(model, options, sortKey, ...) {
  if (is.null(model)) {
    return()
  }

  extraArgs <- list(...)
  hasReference <-
    !inherits(model, c("metamean", "metaprop", "metarate", "metacor")) ||
    !is.na(model$null.effect)

  args <- list(
    x = model,
    # General
    layout = options$forestLayout,
    # Single-arm and correlation models only test overall effect when a null
    # value is specified
    test.overall = options$forestTestOverall && hasReference,
    details = options$forestDetails,
    print.I2.ci = options$forestPrintI2Ci,
    # GLMM does not compute a Tau² confidence interval. Explicitly force it
    # FALSE here to align with the disabled UI.
    print.tau2.ci = options$forestPrintTau2Ci && model$method != "GLMM",
    label.left = if (hasReference) options$labelLeft else "",
    label.right = if (hasReference) options$labelRight else "",
    # Dimensions
    # Toggle horizontal room for footer annotations (and in-subgroup stats).
    # Row and heading labels (pooled, common, random, predict, subgroup) remain
    # at meta's TRUE defaults so they do not overlap same-row data. Favour-label
    # gap adjustments (label.left, label.right) also stay at meta's TRUE
    # defaults so favour labels do not collide with adjacent columns when
    # plot-side gaps are automatic.
    calcwidth.hetstat = options$calcwidth,
    calcwidth.tests = options$calcwidth,
    calcwidth.details = options$calcwidth,
    calcwidth.addline = options$calcwidth,
    # Passed directly with no auto toggle: meta/R/forest.R line 3082 now
    # defaults NULL to 0.
    addrows.below.overall = options$addrowsBelowOverall,
    colgap.left = paste0(options$colgapLeft, options$colgapLeftUnit),
    colgap.right = paste0(options$colgapRight, options$colgapRightUnit),
    # Rounding
    digits = as.integer(options$digitsEffect),
    digits.pval = as.integer(options$digitsPval),
    digits.pval.Q = as.integer(options$digitsPval),
    digits.weight = as.integer(options$digitsWeight),
    digits.I2 = as.integer(options$digitsI2),
    digits.tau2 = as.integer(options$digitsTau2)
  )

  if (!is.null(sortKey)) {
    args$sortvar <- sortKey
  }

  # When custom, pass xlim; when auto, let meta use its own default
  if (options$xlimCustom) {
    args$xlim <- c(options$xlimLower, options$xlimUpper)
  }

  # Omit colgap.forest.left / colgap.forest.right when auto so meta's
  # automatic axis/label/edge spacing takes effect independently per side
  # (Source checkpoint: meta/R/forest.R lines 9678-9723 and 10115-10174).
  if (options$colgapForestLeftCustom) {
    args$colgap.forest.left <- paste0(
      options$colgapForestLeft,
      options$colgapForestLeftUnit
    )
  }

  if (options$colgapForestRightCustom) {
    args$colgap.forest.right <- paste0(
      options$colgapForestRight,
      options$colgapForestRightUnit
    )
  }

  c(args, extraArgs)
}


#' Prepare Forest Sort Key
#'
#' Resolves the active forest sort option to the numeric key passed to
#' `meta::forest(sortvar=)`, caches it in image state, and returns it for the
#' current run. If the image is hidden or already filled, returns the cached
#' `sortKey` from image state and does not recompute sorting.
#'
#' @param image A jamovi Image result element.
#' @param model A `meta` object (e.g., from `meta::metacont`).
#' @param sortBy Sort option name from the UI.
#' @param sortDirection Sort direction (`"asc"` or `"desc"`).
#' @param sortVariable External data variable selected for sorting, if any.
#' @param data Analysis data frame, used when sorting by a data column.
#' @return A numeric sort key, or `NULL` for original ascending order or when
#'   no model is available.
#' @noRd
prepareForestSortKey <- function(
  image,
  model,
  sortBy,
  sortDirection,
  sortVariable,
  data
) {
  if (!image$visible || image$isFilled()) {
    return(image$state$sortKey)
  }

  if (is.null(model)) {
    # Keep image$state NULL (not list(sortKey = NULL)) when no model exists:
    # renderForest() will return FALSE leaving path == "", and a non-NULL
    # state with path == "" leaves the image stuck in ANALYSIS_RENDERING
    # (jmvcore/R/image.R:243-247).
    image$setState(NULL)
    return()
  }

  if (sortBy == "none" && sortDirection == "asc") {
    image$setState(list(sortKey = NULL))
    return()
  }

  sortValue <- switch(
    sortBy,
    none = seq_along(model$TE),
    effect = if (!isTRUE(model$backtransf)) {
      model$TE
    } else if (inherits(model, "metaprop")) {
      # forest.meta() displays the observed event / n for every metaprop study
      # instead of back-transforming TE. This is necessary for PFT, whose
      # transformation depends on each study's n, and for PLN/PLOGIT when a
      # continuity correction makes backtransf(TE) differ from event / n.
      # Applying the rule to every metaprop measure exactly follows upstream
      # and is also valid for PRAW and PAS, whose ordering already agrees with
      # TE. Source: meta/R/forest.R lines 3953-3955 and 6077-6078.
      model$event / model$n
    } else if (inherits(model, "metarate")) {
      # forest.meta() likewise displays the observed event / time for every
      # metarate study instead of back-transforming TE. This is necessary for
      # IRFT, whose transformation depends on exposure time, and for IR/IRLN
      # when a continuity correction makes TE represent a corrected rate.
      # Applying the rule to every metarate measure exactly follows upstream
      # and is also valid when transformed and observed rate orderings agree.
      # Source: meta/R/forest.R lines 3976-3978 and 6079-6080.
      model$event / model$time
    } else if (inherits(model, "metainf") && identical(model$sm, "PFT")) {
      # metainf rows are pooled leave-one-out estimates, not observed studies,
      # so no single event / n is available. For PFT, forest.meta()
      # back-transforms each row using its own harmonic n; this can change the
      # ordering of TE. PRAW, PAS, PLN, and PLOGIT use fixed monotonic
      # back-transformations for leave-one-out estimates, so their displayed
      # ordering agrees with TE. Source: meta/R/forest.R lines 6054-6063 and
      # 6081-6082; meta/R/meta-transf.R lines 225-230.
      meta::backtransf(model$TE, sm = "PFT", n = model$n.harmonic.mean)
    } else if (inherits(model, "metainf") && identical(model$sm, "IRFT")) {
      # metainf rows are pooled leave-one-out estimates, not observed studies,
      # so no single event / time is available. For IRFT, forest.meta()
      # back-transforms each row using its own harmonic exposure time; this can
      # change the ordering of TE. IR, IRS, and IRLN preserve TE ordering for
      # leave-one-out estimates because their inverses are fixed and monotonic.
      # Source: meta/R/forest.R lines 6054-6063 and 6081-6082;
      # meta/R/meta-transf.R lines 235-237.
      meta::backtransf(model$TE, sm = "IRFT", time = model$t.harmonic.mean)
    } else if (identical(model$sm, "VE")) {
      # meta displays VE as 100 * (1 - exp(TE)), which decreases as TE
      # increases. Negating TE therefore gives the same displayed-scale
      # ordering without calculating the full back-transformation.
      # Source: meta/R/meta-transf.R lines 388-389.
      -model$TE
    } else {
      model$TE
    },
    weight = if (isTRUE(model$common)) model$w.common else model$w.random,
    i2 = model$I2,
    tau2 = model$tau2
  )

  if (startsWith(sortBy, "varid::")) {
    sortValue <- data[[sortVariable]]
    # Subgroup models may drop rows with missing subgroup values via `subset`,
    # leaving fewer studies in `model` than in `data`. Apply the same
    # `model$subset` mask to `sortValue` so `sortvar` matches included studies.
    if (!is.null(model$subset)) {
      sortValue <- sortValue[model$subset]
    }
  }

  sortKey <- xtfrm(sortValue)
  if (sortDirection == "desc") {
    sortKey <- -sortKey
  }

  image$setState(list(sortKey = sortKey))
  sortKey
}


#' Update and Cache Forest Plot Dimensions
#'
#' Measures layout dimensions for a dynamic forest plot during `.run()` via
#' `meta::forest_dims()`, applies them to the image via `setSize()`, and stores
#' them in a hidden size cache for `.postInit()` restoration.
#'
#' `meta::forest_dims()` constructs the shared grid layout without drawing any
#' grobs, measures its column widths and row heights on `ragg::agg_record`, and
#' automatically accounts for `details` padding and any top/bottom overhang
#' (such as plot titles or top header rules).
#'
#' Because R evaluates arguments lazily, returning early when the image is
#' hidden or already filled avoids evaluating `args` and forcing model active
#' bindings (e.g., `self$model`, `self$subgroupModels`).
#'
#' For standalone plots (main, leave-one-out, cumulative), `sizeCacheKey` is
#' `NULL` and dimensions are stored directly as `list(w, h)`.
#'
#' For subgroup analyses, multiple plots share a single top-level cache. Passing
#' the subgroup variable name as `sizeCacheKey` stores dimensions in a shared
#' named list (e.g. `list(Country = list(w, h), Age = list(w, h))`). This
#' preserves the cached dimensions of other subgroup variables while updating
#' the entry for the current variable.
#'
#' ## Why `ragg` is the Single Source of Truth
#' In jamovi, dynamic per-device sizing is impossible: `Image$setSize()`
#' accepts only a single logical size (in 72 units per inch) that jamovi
#' reuses for both live rendering and all export formats (`saveAs`):
#' - Live display: `ragg::agg_png` at screen `ppi` (or `grDevices::svg` for
#'   vector mode)
#' - PNG export: `ragg::agg_png` at 144 PPI
#' - PDF export: `grDevices::cairo_pdf`
#' - SVG export: `grDevices::svg`
#' - EPS export: `grDevices::cairo_ps`
#' - PPTX export: `export::graph2ppt` (DrawingML via `rvg`)
#'
#' Base R's `pdf(file = NULL)` measures text with built-in PostScript Helvetica
#' AFM metrics rather than resolving the system's generic `sans` font. This
#' happened to work on Windows and macOS because Helvetica AFM is close in width
#' to the Arial and Helvetica fonts selected by jamovi's rendering devices on
#' those systems. It failed in Linux jamovi because the live ragg renderer
#' resolves generic `sans` through systemfonts/fontconfig to DejaVu Sans, which
#' measured about 13% wider than Helvetica AFM in the device experiment. The old
#' PDF measurement therefore underestimated the width required by the live plot.
#'
#' Each jamovi output format uses a graphics device, and those devices do not
#' always select the exact same default font. The experiment found:
#' - On Windows, ragg (display and PNG), Cairo (PDF, SVG, and EPS; reported as
#'   PostScript name ArialMT), and PowerPoint all use Arial.
#' - On macOS, ragg (display and PNG) and Cairo (PDF, SVG, and EPS) use
#'   Helvetica, while PowerPoint uses Arial.
#' - On the Ubuntu GitHub runner, ragg (display and PNG) and PowerPoint use
#'   DejaVu Sans, while Cairo (PDF, SVG, and EPS) uses the narrower Nimbus Sans.
#'   In the official jamovi Docker image, Cairo (PDF, SVG, and EPS) instead uses
#'   DejaVu Sans because that image has a different set of installed fonts.
#'
#' MetaJam measures with `ragg` because jamovi uses it for the main display and
#' PNG output path. Across tested platforms, the other export devices either
#' resolved to the same sans font (or a close metric match such as Arial and
#' Helvetica) or to a narrower font, so the `ragg` measurement plus
#' `meta::forest_dims()`'s built-in 0.3 in width padding contained all outputs
#' on Windows, Ubuntu, and macOS with no clipping.
#'
#' Specifically, MetaJam passes `device = ragg::agg_record` with `units = "px"`
#' and `dpi = 72`. Using `ragg::agg_record` rather than `"png"` avoids bitmap
#' allocation and temporary files, which is theoretically lighter and keeps the
#' module compatible with jamovi Cloud (where writing temporary files is
#' restricted). Measuring at 72 DPI directly matches jamovi's 72 logical units
#' per inch; testing 72 against 96, 144, and 300 DPI changed width by less than
#' 0.01 in (negligible next to the 0.3 in buffer) with no performance impact.
#'
#' ## Risk of Bias Traffic Light Plot Footnote Overlap on Linux
#' `robvis:::get_width()` estimates width from character counts rather than font
#' metrics. In Linux jamovi, the wider DejaVu Sans can therefore make
#' long domain footnotes collide with the legend. This occurred for ROB2,
#' ROB2-Cluster, ROBINS-I, and ROBINS-E in testing, but not for the shorter
#' QUADAS-2 and QUIPS text. Dynamic font measurement is not justified for this
#' secondary plot; users can widen it when the overlap occurs.
#'
#' ## Future `forestploter` Integration Note
#' `forestploter::forest()` eagerly evaluates unit conversions (e.g. axis
#' height, arrow width, title height) during plot construction, and
#' `forestploter::get_wh()` queries the ambient device. When adding
#' `forestploter`, the entire sequence:
#' 1. Open `ragg::agg_record()`,
#' 2. Construct `forestploter::forest(...)` inside that device,
#' 3. Call `forestploter::get_wh()` on that object,
#' 4. Close the device,
#' must execute within the single `ragg` session to guarantee consistent
#' metrics.
#'
#' @param image A jamovi Image result element (e.g., `self$results$plot`).
#' @param args A named list of arguments for `meta::forest_dims()`, or `NULL`
#'   when the underlying model is unavailable. Not evaluated when the image is
#'   hidden or already filled.
#' @param sizeCache A hidden Group result element with `clearWith: []` used to
#'   persist dimensions across engine requests.
#' @param sizeCacheKey Optional string specifying the subgroup variable name.
#'   When `NULL`, dimensions are stored directly in `sizeCache$state`. When
#'   provided, dimensions are stored under this key in a shared dictionary.
#' @return `NULL` invisibly. Called for side effects (`setSize`, `setState`).
#' @noRd
updateForestSize <- function(image, args, sizeCache, sizeCacheKey = NULL) {
  if (!image$visible || image$isFilled() || is.null(args)) {
    return(invisible(NULL))
  }

  # Image$setSize() expects 72 logical units per inch; units = "px" at dpi = 72
  # returns them directly without manual scaling.
  dims <- do.call(
    meta::forest_dims,
    c(args, list(units = "px", dpi = 72, device = ragg::agg_record))
  )
  w <- dims$width
  h <- dims$height
  image$setSize(width = w, height = h)

  size <- list(w = w, h = h)

  # Standalone plots store a single size; subgroup analyses share one cache
  # keyed by variable
  if (is.null(sizeCacheKey)) {
    sizeCache$setState(size)
  } else {
    # Subgroup plots share a single top-level cache holding a named list of
    # dimensions keyed by variable name. Retrieve the existing cache, update the
    # entry for the current variable, and save it back so other subgroup plots
    # are preserved.
    cachedSizes <- sizeCache$state
    cachedSizes[[sizeCacheKey]] <- size
    sizeCache$setState(cachedSizes)
  }

  invisible(NULL)
}


#' Apply Cached Plot Dimensions
#'
#' Shared `.postInit()` helper. Restores dynamic plot dimensions from a hidden
#' `clearWith: []` cache element whenever the image is visible. See
#' `.postInit()` in `rob.b.R` for details on the lifecycle rationale.
#'
#' For subgroup analyses, passing `sizeCacheKey` retrieves variable-specific
#' dimensions from a shared dictionary.
#'
#' @param image An Image result element (e.g., `self$results$plot`).
#' @param sizeCache A Group result element with `clearWith: []` containing
#'   cached dimensions.
#' @param sizeCacheKey Optional string specifying the subgroup variable name
#'   used to look up dimensions from a shared dictionary.
#' @return `NULL` invisibly. Called for side effects (`setSize`).
#' @noRd
applyCachedSize <- function(image, sizeCache, sizeCacheKey = NULL) {
  size <- sizeCache$state

  # Retrieve variable-specific dimensions from the shared subgroup cache.
  # Subgroup sizes are keyed by variable name so reordering or removing Array
  # items cannot associate a cached size with a different subgroup variable.
  # Entries for removed or renamed variables are intentionally retained: they
  # contain only dimensions, and pruning them would add complexity for
  # negligible benefit. If a name is reused, the old size is temporary and used
  # initially instead of the default size, then replaced in .run().
  if (!is.null(sizeCacheKey)) {
    size <- size[[sizeCacheKey]]
  }

  if (!is.null(size) && image$visible) {
    image$setSize(size$w, size$h)
  }

  invisible(NULL)
}
