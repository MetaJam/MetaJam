#' Compute a Leave-One-Out Model
#'
#' Analysis-agnostic: works with any `meta` object (metacont, metabin, etc.).
#'
#' `meta::metainf()` shows one model and one CI method. We leave `pooled` and
#' `method.random.ci` unspecified so `meta` uses the first choice in each case:
#' common when `model == "both"`, and classic when `methodRandomCi == "both"`.
#'
#' @param self The jamovi `self` object.
#' @return A `metainf` object, or `NULL` if model is NULL.
#' @noRd
computeLeaveOneOutModel <- function(self) {
  # Cross-cycle cache (restored via clearWith)
  cached <- self$results$leaveOneOutText$state
  if (!is.null(cached)) {
    return(cached$value)
  }

  if (is.null(self$model)) {
    return()
  }

  # Match the UI, which enables prediction intervals only when model ==
  # "random". Note that if prediction were enabled for "both", meta::metainf()
  # would switch from the common effect model to random effects.
  prediction <- self$options$leaveOneOutPrediction &&
    self$options$model == "random"

  # Cache for next cycle
  cacheModel(self$results$leaveOneOutText, {
    result <- meta::metainf(self$model, prediction = prediction)

    # Match stripModel(): calls are not used by MetaJam and can become large if
    # this calculation is ever changed to a call-capturing path such as
    # do.call(). Keep $x (already stripped in self$model) because
    # forest.metainf() delegates to forest.metacum(), which reads it for
    # method/continuity-correction info.
    if (!is.null(result)) {
      result$call <- NULL
    }

    result
  })
}


#' Populate the Leave-One-Out Text
#'
#' Called from `.run()` after `hasRequiredVars()` has passed.
#' Skips when hidden or already filled (`clearWith` cache hit). When the
#' leave-one-out model is `NULL` (for example, `k < 2`), writes a title-only
#' placeholder so stale HTML from an earlier run is cleared.
#'
#' @param self The jamovi `self` object.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
populateLeaveOneOutText <- function(self) {
  textResult <- self$results$leaveOneOutText
  if (!textResult$visible || textResult$isFilled()) {
    return(invisible(NULL))
  }

  title <- "Leave-One-Out Analysis Summary"
  model <- self$leaveOneOutModel
  if (is.null(model)) {
    textResult$setContent(asHtml(title = title))
    return(invisible(NULL))
  }

  textResult$setContent(
    asHtml(
      summary(model),
      title = title,
      modifier = function(out) {
        if (length(out) > 0 && out[1] == "Leave-one-out meta-analysis") {
          out[-c(1, 2)]
        } else {
          out
        }
      }
    )
  )

  invisible(NULL)
}


#' Build Leave-One-Out Forest Plot Arguments
#'
#' Builds the argument list for a leave-one-out meta-analysis forest plot,
#' suitable for `meta::forest()` and `meta::forest_dims()`.
#'
#' @param self The jamovi `self` object.
#' @param sortKey Precomputed sort key from `prepareForestSortKey()`.
#' @return A named list of arguments for `meta::forest()` /
#'   `meta::forest_dims()`, or `NULL` if the leave-one-out model is unavailable.
#' @noRd
buildLeaveOneOutForestArgs <- function(self, sortKey) {
  leaveOneOutModel <- self$leaveOneOutModel
  options <- self$options

  if (is.null(leaveOneOutModel)) {
    return()
  }

  hasReference <-
    !inherits(
      self$model,
      c("metamean", "metaprop", "metarate", "metacor")
    ) ||
    !is.na(self$model$null.effect)

  args <- list(
    x = leaveOneOutModel,
    # General
    layout = options$leaveOneOutForestLayout,
    details = options$leaveOneOutForestDetails,
    label.left = if (hasReference) options$leaveOneOutLabelLeft else "",
    label.right = if (hasReference) options$leaveOneOutLabelRight else "",
    # Use superscript column headers for I2 and Tau2 in leave-one-out plots
    label.tau2 = "Tau\u00b2",
    label.I2 = "I\u00b2",
    # Dimensions
    calcwidth.hetstat = options$leaveOneOutCalcwidth,
    calcwidth.tests = options$leaveOneOutCalcwidth,
    calcwidth.details = options$leaveOneOutCalcwidth,
    calcwidth.addline = options$leaveOneOutCalcwidth,
    # Passed directly with no auto toggle: meta/R/forest.R line 3082 now
    # defaults NULL to 0.
    addrows.below.overall = options$leaveOneOutAddrowsBelowOverall,
    colgap.left = paste0(
      options$leaveOneOutColgapLeft,
      options$leaveOneOutColgapLeftUnit
    ),
    colgap.right = paste0(
      options$leaveOneOutColgapRight,
      options$leaveOneOutColgapRightUnit
    ),
    # Rounding
    digits = as.integer(options$leaveOneOutDigitsEffect),
    digits.pval = as.integer(options$leaveOneOutDigitsPval),
    digits.I2 = as.integer(options$leaveOneOutDigitsI2),
    digits.tau2 = as.integer(options$leaveOneOutDigitsTau2),
    digits.tau = as.integer(options$leaveOneOutDigitsTau2)
  )

  if (!is.null(sortKey)) {
    args$sortvar <- sortKey
  }

  if (options$leaveOneOutXlimCustom) {
    args$xlim <- c(options$leaveOneOutXlimLower, options$leaveOneOutXlimUpper)
  }

  # Omit colgap.forest.* when auto so meta's automatic spacing applies
  # independently per side (see buildForestArgs()).
  if (options$leaveOneOutColgapForestLeftCustom) {
    args$colgap.forest.left <- paste0(
      options$leaveOneOutColgapForestLeft,
      options$leaveOneOutColgapForestLeftUnit
    )
  }

  if (options$leaveOneOutColgapForestRightCustom) {
    args$colgap.forest.right <- paste0(
      options$leaveOneOutColgapForestRight,
      options$leaveOneOutColgapForestRightUnit
    )
  }

  args
}
