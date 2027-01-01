#' Compute a Cumulative Meta-Analysis Model
#'
#' Analysis-agnostic: works with any supported `meta` object. Studies can be
#' sorted by their original order, standard error, or a selected data variable.
#'
#' `meta::metacum()` shows one model and one CI method. We leave `pooled` and
#' `method.random.ci` unspecified so `meta` uses the first choice in each case:
#' common when `model == "both"`, and classic when `methodRandomCi == "both"`.
#'
#' @param self The jamovi `self` object.
#' @return A `metacum` object, or `NULL` if model is NULL.
#' @noRd
computeCumulativeModel <- function(self) {
  # Cross-cycle cache (restored via clearWith)
  cached <- self$results$cumulativeText$state
  if (!is.null(cached)) {
    return(cached$value)
  }

  if (is.null(self$model)) {
    return()
  }

  options <- self$options

  # Match the UI, which enables prediction intervals only when model ==
  # "random". Note that if prediction were enabled for "both", meta::metacum()
  # would switch from the common effect model to random effects.
  prediction <- options$cumulativePrediction && options$model == "random"

  if (
    options$cumulativeSortBy == "none" &&
      options$cumulativeSortDirection == "asc"
  ) {
    sortKey <- NULL
  } else {
    # Prepare the cumulative sort key
    sortValue <- switch(
      options$cumulativeSortBy,
      none = seq_along(self$model$TE),
      se = self$model$seTE
    )

    if (startsWith(options$cumulativeSortBy, "varid::")) {
      data <- self$data
      # jamovi lifecycle guard: A user in jamovi cannot pass NULL data;
      # during a normal .run() cycle, jamovi always provides a data.frame
      # (with at least one row). The ONLY time self$data is NULL is during
      # later internal phases like image rendering or save/export, when
      # jamovi actively clears it. In these later stages, we rely purely on
      # cached models. If the cumulative model is missing from the cache, it
      # means an error occurred during the .run() phase. We do not need to
      # calculate it again. Furthermore, calculating a cumulative model sorted
      # by a selected variable requires the original data, which are unavailable
      # in this phase. Attempting this with NULL data would crash with a new,
      # confusing error. Returning NULL safely aborts the attempt and preserves
      # the original .run() error.
      if (is.null(data)) {
        return()
      }

      sortValue <- data[[options$cumulativeSortVariable]]
    }

    sortKey <- xtfrm(sortValue)
    if (options$cumulativeSortDirection == "desc") {
      sortKey <- -sortKey
    }
  }

  # Cache for next cycle
  cacheModel(self$results$cumulativeText, {
    result <- if (is.null(sortKey)) {
      meta::metacum(self$model, prediction = prediction)
    } else {
      meta::metacum(
        self$model,
        sortvar = sortKey,
        prediction = prediction
      )
    }

    # Match stripModel(): calls are not used by MetaJam and can become large if
    # this calculation is ever changed to a call-capturing path such as
    # do.call(). Keep $x (already stripped in self$model) because
    # forest.metacum() reads it for method/continuity-correction details.
    if (!is.null(result)) {
      result$call <- NULL
    }

    result
  })
}


#' Populate the Cumulative Meta-Analysis Text
#'
#' Called from `.run()` after `hasRequiredVars()` has passed.
#' Skips when hidden or already filled (`clearWith` cache hit). When the
#' cumulative model is `NULL` (for example, `k < 2`), writes a title-only
#' placeholder so stale HTML from an earlier run is cleared.
#'
#' @param self The jamovi `self` object.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
populateCumulativeText <- function(self) {
  textResult <- self$results$cumulativeText
  if (!textResult$visible || textResult$isFilled()) {
    return(invisible(NULL))
  }

  title <- "Cumulative Meta-Analysis Summary"
  model <- self$cumulativeModel
  if (is.null(model)) {
    textResult$setContent(asHtml(title = title))
    return(invisible(NULL))
  }

  textResult$setContent(
    asHtml(
      summary(model),
      title = title,
      modifier = function(out) {
        if (length(out) > 0 && out[1] == "Cumulative meta-analysis") {
          out[-c(1, 2)]
        } else {
          out
        }
      }
    )
  )

  invisible(NULL)
}


#' Build Cumulative Forest Plot Arguments
#'
#' Builds the argument list for a cumulative meta-analysis forest plot,
#' suitable for `meta::forest()` and `meta::forest_dims()`.
#'
#' @param self The jamovi `self` object.
#' @return A named list of arguments for `meta::forest()` /
#'   `meta::forest_dims()`, or `NULL` if the cumulative model is unavailable.
#' @noRd
buildCumulativeForestArgs <- function(self) {
  cumulativeModel <- self$cumulativeModel
  options <- self$options

  if (is.null(cumulativeModel)) {
    return()
  }

  hasReference <-
    !inherits(
      self$model,
      c("metamean", "metaprop", "metarate", "metacor")
    ) ||
    !is.na(self$model$null.effect)

  args <- list(
    x = cumulativeModel,
    # General
    layout = options$cumulativeForestLayout,
    details = options$cumulativeForestDetails,
    label.left = if (hasReference) options$cumulativeLabelLeft else "",
    label.right = if (hasReference) options$cumulativeLabelRight else "",
    # Use superscript column headers for I2 and Tau2
    label.tau2 = "Tau\u00b2",
    label.I2 = "I\u00b2",
    # Dimensions
    calcwidth.hetstat = options$cumulativeCalcwidth,
    calcwidth.tests = options$cumulativeCalcwidth,
    calcwidth.details = options$cumulativeCalcwidth,
    calcwidth.addline = options$cumulativeCalcwidth,
    # Passed directly with no auto toggle: meta/R/forest.R line 3082 now
    # defaults NULL to 0.
    addrows.below.overall = options$cumulativeAddrowsBelowOverall,
    colgap.left = paste0(
      options$cumulativeColgapLeft,
      options$cumulativeColgapLeftUnit
    ),
    colgap.right = paste0(
      options$cumulativeColgapRight,
      options$cumulativeColgapRightUnit
    ),
    # Rounding
    digits = as.integer(options$cumulativeDigitsEffect),
    digits.pval = as.integer(options$cumulativeDigitsPval),
    digits.I2 = as.integer(options$cumulativeDigitsI2),
    digits.tau2 = as.integer(options$cumulativeDigitsTau2),
    digits.tau = as.integer(options$cumulativeDigitsTau2)
  )

  if (options$cumulativeXlimCustom) {
    args$xlim <- c(options$cumulativeXlimLower, options$cumulativeXlimUpper)
  }

  # Omit colgap.forest.* when auto so meta's automatic spacing applies
  # independently per side (see buildForestArgs()).
  if (options$cumulativeColgapForestLeftCustom) {
    args$colgap.forest.left <- paste0(
      options$cumulativeColgapForestLeft,
      options$cumulativeColgapForestLeftUnit
    )
  }

  if (options$cumulativeColgapForestRightCustom) {
    args$colgap.forest.right <- paste0(
      options$cumulativeColgapForestRight,
      options$cumulativeColgapForestRightUnit
    )
  }

  args
}
