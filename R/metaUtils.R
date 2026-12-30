#' Initialize the Placeholder
#'
#' Called from `.init()` to show an example-datasets tip and citation note
#' before required variables are assigned, and hide the placeholder once they
#' are present.
#'
#' @param self The jamovi `self` object.
#' @param requiredVars Character vector of option names that must be assigned
#'   for the analysis to run.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
initPlaceholder <- function(self, requiredVars) {
  placeholder <- self$results$placeholder
  show <- !hasRequiredVars(self$options, requiredVars)
  placeholder$setVisible(show)

  if (show) {
    content <- paste(
      # Reset default <p> margins (12px top/bottom) so there is no extra gap
      # under the title and no stacking with jamovi's 12px bottom padding,
      # leaving 8px between paragraphs. Widen line-height from default (~1.2)
      # to 1.5 for more comfortable spacing across wrapped lines.
      '<p style="margin: 0 0 8px 0; line-height: 1.5;">',
      "Want to try an example? Open the file menu in the top-left corner",
      "and choose <strong>Open</strong> &rarr;",
      "<strong>Data Library</strong> &rarr; <strong>MetaJam</strong>.",
      "</p>",
      # Soften the citation from jamovi's #333333 body color so the two notes
      # stay visually distinct without shrinking below jamovi's 12px body font.
      '<p style="margin: 0; line-height: 1.5; color: #555555;">',
      "If you use MetaJam in your work,",
      "please cite it to support further development:<br>",
      "Darwish, N. E., Abdelmageed, A., Rezq, Z.,",
      "&amp; Osman, A. S. A. (2026).",
      "<em>MetaJam: Meta-Analysis for jamovi</em>.",
      '<a href="https://doi.org/10.5281/zenodo.21226177"',
      'target="_blank">https://doi.org/10.5281/zenodo.21226177</a>',
      "</p>"
    )
    placeholder$setContent(content)
  }

  invisible(NULL)
}


#' Initialize a Text Skeleton
#'
#' Called from `.init()` to show a titled HTML placeholder before the
#' model is available (e.g., when required variables are not yet assigned).
#' Uses `hasRequiredVars()` instead of checking the model directly to
#' avoid forcing the model active binding.
#'
#' @param textResult Html result element (e.g., `self$results$text`).
#' @param options The `self$options` object from a jamovi analysis.
#' @param requiredVars Character vector of option names that must be
#'   assigned for the model to compute.
#' @param title A string to use as the HTML title.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
initText <- function(textResult, options, requiredVars, title) {
  if (textResult$visible && !hasRequiredVars(options, requiredVars)) {
    textResult$setContent(asHtml(title = title))
  }

  invisible(NULL)
}


#' Populate the Main Summary Text
#'
#' Called from `.run()` after `hasRequiredVars()` has passed.
#' Skips when hidden or already filled (`clearWith` cache hit). When the
#' model is `NULL`, writes a title-only placeholder so stale HTML from an
#' earlier run is cleared.
#'
#' @param self The jamovi `self` object.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
populateMainText <- function(self) {
  textResult <- self$results$text
  if (!textResult$visible || textResult$isFilled()) {
    return(invisible(NULL))
  }

  title <- "Meta-Analysis Summary"
  model <- self$model
  if (is.null(model)) {
    textResult$setContent(asHtml(title = title))
    return(invisible(NULL))
  }

  textResult$setContent(asHtml(summary(model), title = title))

  invisible(NULL)
}


#' Check Whether Required Variables Are Assigned
#'
#' Lightweight check that avoids triggering model computation.
#' Used as a guard in `.run()` instead of `is.null(self$model)` so
#' the model active binding is not forced unnecessarily.
#'
#' @param options A Jamovi options object.
#' @param vars Character vector of variable option names that must be assigned.
#' @return `TRUE` if all required variables are non-NULL, `FALSE` otherwise.
#' @noRd
hasRequiredVars <- function(options, vars) {
  for (opt in vars) {
    if (is.null(options[[opt]])) return(FALSE)
  }
  TRUE
}


#' Omit Rows Where All Required Variables Are Empty
#'
#' Omits rows where all required variables are missing. Labels, moderators,
#' sorting variables, and optional variables do not determine whether a row is
#' empty, and partially complete rows are retained. Emits an informational
#' message listing the omitted rows by row name, or stops with an error if all
#' rows are empty.
#'
#' This supports keeping several outcomes in one datasheet with a shared
#' study label column. A study may have data for one outcome but none for
#' another. For each analysis, rows with no data in any required variable
#' are omitted from the analysis. The original datasheet is unchanged,
#' so those studies can still be used for other outcomes.
#'
#' Temporarily assign the returned data frame to `private$.data` in `.run()` so
#' all downstream models, subgroups, and sorting use the same filtered rows.
#'
#' We omit rows at the start of `.run()` because it is currently the only
#' lifecycle stage in MetaJam with access to the dataset. Other stages do not
#' have access to the full data: `.init()` and `.postInit()` only receive column
#' metadata, while image rendering and export run with `self$data` set to `NULL`
#' because plots rely on cached models rather than requesting raw data
#' (`requiresData` is not enabled). If another stage accesses raw data in the
#' future, apply the same row omission there.
#'
#' @param self The jamovi analysis object.
#' @param requiredVars Character vector of option names for the variables
#'   required by this analysis, such as `c("eventE", "nE", "eventC", "nC")`.
#' @return The data frame with empty rows omitted.
#' @noRd
omitEmptyRows <- function(self, requiredVars) {
  data <- self$data
  options <- self$options
  emptyRows <- rep(TRUE, nrow(data))

  for (optionName in requiredVars) {
    column <- data[[options[[optionName]]]]
    emptyRows <- emptyRows & is.na(jmvcore::toNumeric(column))
  }

  if (all(emptyRows)) {
    jmvcore::reject("All required variables are empty.")
  }

  if (!any(emptyRows)) {
    return(data)
  }

  omitted <- sum(emptyRows)
  message(
    "Omitted ",
    omitted,
    " row",
    if (omitted == 1) "" else "s",
    " (",
    formatOmittedRows(rownames(data)[emptyRows]),
    ") because all required variables are empty in ",
    if (omitted == 1) "this row." else "these rows."
  )

  filteredData <- data[!emptyRows, , drop = FALSE]

  # Like jmvcore::naOmit(), restore column attributes after row subsetting.
  # This preserves jamovi's numeric value mappings for downstream conversion.
  for (columnName in names(data)) {
    attributes(filteredData[[columnName]]) <- attributes(data[[columnName]])
  }

  filteredData
}


#' Format a List of Omitted Row Labels for Notices
#'
#' Collapses row labels into a readable comma-separated string, capping long
#' lists (e.g., `"2, 4, 8, and 190 more"`) so notices stay compact on large
#' datasheets.
#'
#' @param rowLabels Character vector of omitted row labels (typically from
#'   `rownames(data)`).
#' @param maxShown Maximum number of row labels to display verbatim before
#'   summarizing the remainder.
#' @return A single formatted string.
#' @noRd
formatOmittedRows <- function(rowLabels, maxShown = 10) {
  n <- length(rowLabels)
  if (n <= maxShown) {
    return(paste(rowLabels, collapse = ", "))
  }

  paste0(
    paste(rowLabels[seq_len(maxShown)], collapse = ", "),
    ", and ",
    n - maxShown,
    " more"
  )
}


#' Coerce a Vector to an Unordered Factor
#'
#' Converts `x` to a factor via `as.factor()` and strips only the `"ordered"`
#' S3 class. Jamovi supplies ordinal variables as `c("ordered", "factor")`,
#' which `as.factor()` leaves unchanged. Keeping `"ordered"` causes
#' `meta::metareg()` (`metafor` / `stats::model.matrix()`) to fit orthogonal
#' polynomial contrasts (`contr.poly`, producing `.L`/`.Q` terms) instead of
#' standard treatment contrasts against the reference level.
#'
#' Removing `"ordered"` with `setdiff()` instead of calling
#' `factor(..., ordered = FALSE)` preserves custom level order, unused factor
#' levels, attributes, and any additional S3 classes.
#'
#' @param x A vector or factor to coerce.
#' @return An unordered factor with original levels and non-ordered classes
#'   preserved.
#' @noRd
asFactor <- function(x) {
  x <- as.factor(x)
  class(x) <- setdiff(class(x), "ordered")
  x
}


#' Prepare Model Objects for Fixed-Size Images
#'
#' Fixed-size images do not pass through `updateForestSize()`. Forest images
#' force their model during `.run()` when visible and stale because their
#' dynamic size must be measured before rendering. Fixed-size images have no
#' size-preparation step, so this helper prepares their model during `.run()`
#' before jamovi clears `self$data` and image rendering begins.
#'
#' Each element in `images` can be either a single `Image` or an `Array` of
#' images (such as each meta-regression block's `bubblePlots` Array). For every
#' element, this helper checks two things:
#' - `$visible`: whether that `Image` or `Array` is visible (hidden elements
#'   are ignored).
#' - `$isFilled()`: whether it already has a rendered image. On an `Array`,
#'   `Array$isFilled()` checks all visible child images inside the array and
#'   returns `FALSE` if any single child image still needs rendering.
#'
#' If at least one visible element is not yet filled, `force(model)` is called.
#' For multi-block collections like `self$metaRegModels`, forcing the binding
#' does not mean refitting every block (e.g., after a plot-only change or
#' resizing a single plot): `computeMetaRegModels()` restores already-cached
#' blocks, skips blocks with no visible output, and fits only the remaining
#' uncached visible blocks.
#'
#' @param model A model active binding, such as `self$model` or
#'   `self$metaRegModels`. It is only forced when at least one visible image
#'   needs rendering.
#' @param images An `Image` or `Array` result element, or a list of them, that
#'   depends on the model.
#' @return `NULL` invisibly. Called for the side effect of forcing `model`.
#' @noRd
prepareModelForImages <- function(model, images) {
  if (!is.list(images)) {
    images <- list(images)
  }

  needsModel <- any(vapply(
    images,
    function(image) image$visible && !image$isFilled(),
    logical(1)
  ))

  if (needsModel) {
    force(model)
  }

  invisible(NULL)
}


#' Strip Internal Environments to Prevent Memory Leaks
#'
#' R's `do.call()` injects entire function closures into the model's `$call`
#' when we invoke the functions dynamically. Additionally, the `meta` package
#' internally creates environments and closures for certain components (like
#' GLMM fits in metaprop/metabin/metarate). This utility strips these heavy
#' closures and formula environments out before caching the model to prevent
#' massive serialization size bloat. It applies to base `meta` objects
#' (metacont, metabin, metaprop, metarate, etc.).
#'
#' @param model A `meta` object.
#' @return The cleaned model.
#' @noRd
stripModel <- function(model) {
  # Guard against NULL models before touching fields so callers never have to
  # rely on R's no-op behavior for NULL field removal, and future non-NULL
  # assignments cannot turn NULL into a list.
  if (is.null(model)) {
    return(NULL)
  }

  # 1. Base models: strip the heavy do.call closures.
  model$call <- NULL

  # metagen stores custom transformations as character names in func.transf /
  # func.backtransf, not as function closures. These fields therefore do not
  # cause the model$call serialization bloat and must not be stripped. meta
  # later executes a stored name with:
  #
  # do.call(func, c(list(x), args))
  #
  # If MetaJam adds custom transformations, define them at package level so
  # later Jamovi RUN, render, and SAVE requests can find them, and keep
  # args.transf and args.backtransf serializable. Current MetaJam measures use
  # meta's built-in transformations, and these custom-function fields are NULL.

  # 2. GLMM models: strip internal closures and data environments generated by
  # meta. The data objects are actually environments that capture the R6
  # execution context.
  model$.glmm.common$call <- NULL
  model$.glmm.common$data <- NULL
  if (!is.null(model$.glmm.common$formula)) {
    environment(model$.glmm.common$formula) <- baseenv()
  }

  model$.glmm.random$call <- NULL
  model$.glmm.random$data <- NULL
  if (!is.null(model$.glmm.random$formula)) {
    environment(model$.glmm.random$formula) <- baseenv()
  }

  # 3. Internal metafor::rma model objects (rma.mv for three-level, rma.uni for
  # user-specified weights). Only populated when keeprma = TRUE (default FALSE).
  # MetaJam never reads from them, and nothing in the meta package reads them
  # back either — they are write-only. Safe to NULL unconditionally.
  model$rma.three.level <- NULL
  model$rma.usw.c <- NULL
  model$rma.usw.r <- NULL

  model
}
