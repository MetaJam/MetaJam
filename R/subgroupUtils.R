#' Initialize Subgroup Models
#'
#' Adds one group per subgroup variable to the `subgroupModels` Array
#' and sets dynamic Group titles. Unlike meta-regression where empty
#' blocks are possible and need title-only placeholders, subgroup items
#' are only created when variables are assigned and visibility is
#' controlled by `length(subgroupVariables) > 0` in r.yaml. When required
#' variables are missing, a title-only placeholder is set on the text
#' element (same pattern as `initText()`).
#'
#' @param self The jamovi `self` object.
#' @param requiredVars Character vector of option names that must be
#'   assigned for the model to compute.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
initSubgroupModels <- function(self, requiredVars) {
  modelsArray <- self$results$subgroupModels
  options <- self$options
  vars <- options$subgroupVariables
  hasVars <- hasRequiredVars(options, requiredVars)

  for (i in seq_along(vars)) {
    modelsArray$addItem(key = i)
    group <- modelsArray$get(key = i)
    group$setTitle(
      paste0("Subgroup Analysis: ", vars[[i]])
    )

    if (group$subgroupText$visible && !hasVars) {
      group$subgroupText$setContent(
        asHtml(title = "Subgroup Analysis Summary")
      )
    }
  }

  invisible(NULL)
}


#' Populate Subgroup Text for All Variables
#'
#' Called from `.run()` after `hasRequiredVars()` has passed.
#' Skips per variable when hidden or already filled (`clearWith` cache hit).
#' When a subgroup model is `NULL`, writes a title-only placeholder so stale
#' HTML from an earlier run is cleared.
#'
#' @param self The jamovi `self` object.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
populateSubgroupTexts <- function(self) {
  modelsArray <- self$results$subgroupModels
  title <- "Subgroup Analysis Summary"

  for (i in seq_along(self$options$subgroupVariables)) {
    textResult <- modelsArray$get(key = i)$subgroupText

    if (!textResult$visible || textResult$isFilled()) {
      next
    }

    model <- self$subgroupModels[[i]]
    if (is.null(model)) {
      textResult$setContent(asHtml(title = title))
      next
    }

    textResult$setContent(
      asHtml(summary(model), title = title)
    )
  }

  invisible(NULL)
}


#' Build Subgroup Forest Plot Arguments
#'
#' Generic helper that builds the argument list for a subgroup forest plot.
#' Maps subgroup-prefixed Jamovi options to the standard option names that
#' `buildForestArgs()` expects, then delegates. Subgroup-specific `forest.meta`
#' arguments are forwarded alongside any analysis-specific `...` arguments.
#'
#' Analysis-specific builders (e.g. `buildContSubgroupForestArgs`) should
#' call this after injecting any type-specific arguments into `...`
#' (e.g. `label.e`, `label.c`, `label.e.attach`).
#'
#' @param model A `meta` object with subgroup results.
#' @param options A Jamovi options object with `subgroup*` fields.
#' @param sortKey Precomputed sort key from `prepareForestSortKey()`.
#' @param ... Extra arguments forwarded to `buildForestArgs()` for
#'   `meta::forest()` / `meta::forest_dims()`. Used by analysis-specific
#'   builders for type-specific args.
#' @return A named list of arguments for `meta::forest()` /
#'   `meta::forest_dims()`, or `NULL` if `model` is `NULL`.
#' @noRd
buildSubgroupForestArgs <- function(model, options, sortKey, ...) {
  if (is.null(model)) {
    return()
  }

  # Map subgroup-prefixed options → standard option names for buildForestArgs()
  mapped <- list(
    forestLayout = options$subgroupForestLayout,
    forestTestOverall = options$subgroupForestTestOverall,
    forestDetails = options$subgroupForestDetails,
    forestPrintI2Ci = options$subgroupForestPrintI2Ci,
    forestPrintTau2Ci = options$subgroupForestPrintTau2Ci,
    labelLeft = options$subgroupLabelLeft,
    labelRight = options$subgroupLabelRight,
    xlimCustom = options$subgroupXlimCustom,
    xlimLower = options$subgroupXlimLower,
    xlimUpper = options$subgroupXlimUpper,
    calcwidth = options$subgroupCalcwidth,
    addrowsBelowOverall = options$subgroupAddrowsBelowOverall,
    colgapLeft = options$subgroupColgapLeft,
    colgapLeftUnit = options$subgroupColgapLeftUnit,
    colgapRight = options$subgroupColgapRight,
    colgapRightUnit = options$subgroupColgapRightUnit,
    colgapForestLeftCustom = options$subgroupColgapForestLeftCustom,
    colgapForestLeft = options$subgroupColgapForestLeft,
    colgapForestLeftUnit = options$subgroupColgapForestLeftUnit,
    colgapForestRightCustom = options$subgroupColgapForestRightCustom,
    colgapForestRight = options$subgroupColgapForestRight,
    colgapForestRightUnit = options$subgroupColgapForestRightUnit,
    digitsEffect = options$subgroupDigitsEffect,
    digitsPval = options$subgroupDigitsPval,
    digitsWeight = options$subgroupDigitsWeight,
    digitsI2 = options$subgroupDigitsI2,
    digitsTau2 = options$subgroupDigitsTau2
  )

  buildForestArgs(
    model,
    mapped,
    sortKey = sortKey,
    overall = options$subgroupForestOverall,
    overall.hetstat = options$subgroupForestOverall,
    # Single-arm and correlation models only test subgroup effects when a null
    # value is specified
    test.effect.subgroup = options$subgroupForestTestEffect &&
      (!inherits(
        model,
        c("metamean", "metaprop", "metarate", "metacor")
      ) ||
        !is.na(model$null.effect)),
    test.subgroup = options$subgroupForestTestSubgroup,
    print.subgroup.name = options$printSubgroupName,
    ...
  )
}


#' Apply Subgroup Arguments and Omit Missing Subgroup Rows
#'
#' Attaches `subgroup`, `subgroup.name`, and (when missing values are present)
#' `subset` to a copy of the base `meta` argument list. Passing `subset` lets
#' `meta` exclude rows with missing subgroup assignments before its internal
#' `chkmiss(subgroup)` check, while preserving the logical inclusion mask in
#' `model$subset` for downstream external forest sorting.
#'
#' Call this inside `cacheModel()` so the omission INFO message is stored
#' with the cached subgroup model and displayed inside that subgroup's Group.
#'
#' @param args Base argument list built by `build*ModelArgs()`.
#' @param data The analysis data frame (`self$data`, after `omitEmptyRows()`).
#' @param varName Character string name of the subgroup column.
#' @return Updated argument list ready for `do.call(meta::meta*, ...)`.
#' @noRd
applySubgroupArgs <- function(args, data, varName) {
  subgroup <- asFactor(data[[varName]])
  args$subgroup <- subgroup
  args$subgroup.name <- varName

  missingRows <- is.na(subgroup)
  if (all(missingRows)) {
    jmvcore::reject(
      'All included studies have missing values in the subgroup variable "{}".',
      code = NULL,
      varName
    )
  }

  if (any(missingRows)) {
    omitted <- sum(missingRows)
    message(
      "Omitted ",
      omitted,
      " row",
      if (omitted == 1) "" else "s",
      " (",
      formatOmittedRows(rownames(data)[missingRows]),
      ") with missing values in \"",
      varName,
      "\"."
    )
    args$subset <- !missingRows
  } else {
    args$subset <- NULL
  }

  args
}
