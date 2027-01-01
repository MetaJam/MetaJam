#' Compute a Binary Outcome Meta-Analysis Model
#'
#' Builds the shared argument list via `buildBinModelArgs()` and calls
#' `meta::metabin()`.
#'
#' @param self The jamovi `self` object.
#' @return A `meta::metabin` object, or `NULL` if required columns are missing.
#' @noRd
computeBinModel <- function(self) {
  cached <- self$results$text$state
  if (!is.null(cached)) {
    return(cached$value)
  }

  args <- buildBinModelArgs(self)
  if (is.null(args)) {
    return()
  }

  cacheModel(self$results$text, {
    model <- relabelBinWarnings(do.call(meta::metabin, args))
    stripModel(model)
  })
}


#' Compute Binary Outcome Subgroup Models for All Variables
#'
#' Iterates over `options$subgroupVariables`, building a model for each
#' variable by calling `meta::metabin()` with `subgroup=`.
#'
#' @param self The jamovi `self` object.
#' @return A list of `meta::metabin` objects with subgroup results, or `NULL`
#'   if no subgroup variables are assigned.
#' @noRd
computeBinSubgroupModels <- function(self) {
  vars <- self$options$subgroupVariables
  if (length(vars) == 0) {
    return()
  }

  modelsArray <- self$results$subgroupModels
  models <- vector("list", length(vars))
  missing <- integer()

  # We must restore cached subgroup models BEFORE entering the calculation path.
  # If a model is missing from the cache during later lifecycle phases (e.g.,
  # image rendering or save/export), it means its calculation failed during the
  # .run() phase and threw an error. In these later phases, jamovi clears
  # self$data and it becomes NULL. If we attempted to recalculate the missing
  # model with NULL data via buildBinModelArgs(), it would crash with a new,
  # confusing error that masks the original .run() failure. To prevent this,
  # buildBinModelArgs() checks if data is NULL and safely aborts, ensuring the
  # true error is shown.
  for (i in seq_along(vars)) {
    cacheElement <- modelsArray$get(key = i)$subgroupText

    # Use [i] <- list(...) rather than [[i]] <- so a NULL cached value preserves
    # slot i instead of deleting it and shifting subsequent models.
    cached <- cacheElement$state
    if (!is.null(cached)) {
      models[i] <- list(cached$value)
      next
    }

    missing <- c(missing, i)
  }

  if (length(missing) == 0) {
    return(models)
  }

  args <- buildBinModelArgs(self)
  if (is.null(args)) {
    return(models)
  }

  args$tau.common <- self$options$tauCommon
  args$prediction.subgroup <- self$options$predictionSubgroup &&
    self$options$model %in% c("both", "random")
  # Subgroup models are only printed/plotted, so avoid caching their data.
  args$keepdata <- FALSE

  for (i in missing) {
    cacheElement <- modelsArray$get(key = i)$subgroupText

    # Use [i] <- list(...) so a NULL value preserves slot i instead of deleting
    # it.
    models[i] <- list(
      cacheModel(cacheElement, {
        subgroupArgs <- applySubgroupArgs(args, self$data, vars[[i]])
        model <- relabelBinWarnings(do.call(meta::metabin, subgroupArgs))
        stripModel(model)
      })
    )
  }

  models
}


#' Build Metabin-Specific Forest Plot Arguments
#'
#' Adds binary-outcome column label attachments so the group header spans the
#' Events / Total columns and delegates to `buildForestArgs()`.
#'
#' @param self The jamovi `self` object.
#' @param sortKey Precomputed sort key from `prepareForestSortKey()`.
#' @return A named list of arguments for `meta::forest()` /
#'   `meta::forest_dims()`, or `NULL` if the model is unavailable.
#' @noRd
buildBinForestArgs <- function(self, sortKey) {
  model <- self$model
  options <- self$options

  if (is.null(model)) {
    return()
  }

  if (options$forestLayout %in% c("meta", "meta8", "RevMan5")) {
    buildForestArgs(
      model,
      options,
      sortKey = sortKey,
      label.e = options$labelE,
      label.c = options$labelC,
      label.e.attach = c("event.e", "n.e"),
      label.c.attach = c("event.c", "n.c"),
      just.label.e = "center",
      just.label.c = "center"
    )
  } else {
    buildForestArgs(
      model,
      options,
      sortKey = sortKey,
      label.e = options$labelE,
      label.c = options$labelC
    )
  }
}


#' Build Metabin Subgroup Forest Plot Arguments
#'
#' Adds binary-outcome column label attachments and delegates to
#' `buildSubgroupForestArgs()`.
#'
#' @param self The jamovi `self` object.
#' @param key The jamovi array item key (e.g. `image$parent$key`).
#' @param sortKey Precomputed sort key from `prepareForestSortKey()`.
#' @return A named list of arguments for `meta::forest()` /
#'   `meta::forest_dims()`, or `NULL` if the subgroup model is unavailable.
#' @noRd
buildBinSubgroupForestArgs <- function(self, key, sortKey) {
  model <- self$subgroupModels[[key]]
  options <- self$options

  if (is.null(model)) {
    return()
  }

  if (options$subgroupForestLayout %in% c("meta", "meta8", "RevMan5")) {
    buildSubgroupForestArgs(
      model,
      options,
      sortKey = sortKey,
      label.e = options$subgroupLabelE,
      label.c = options$subgroupLabelC,
      label.e.attach = c("event.e", "n.e"),
      label.c.attach = c("event.c", "n.c"),
      just.label.e = "center",
      just.label.c = "center"
    )
  } else {
    buildSubgroupForestArgs(
      model,
      options,
      sortKey = sortKey,
      label.e = options$subgroupLabelE,
      label.c = options$subgroupLabelC
    )
  }
}


#' Build Common metabin() Arguments
#'
#' Loads data from the analysis object, curates numeric columns, and returns the
#' argument list ready for `meta::metabin()`.
#'
#' Core study data are passed as vectors rather than via `data=` so cached
#' meta objects do not retain the full Jamovi data frame. Meta-regression
#' appends only its selected moderator columns later.
#'
#' @param self The jamovi `self` object.
#' @return A named list of arguments for `meta::metabin()`, or `NULL` if
#'   required columns are missing.
#' @noRd
buildBinModelArgs <- function(self) {
  data <- self$data
  options <- self$options
  required <- c("eventE", "nE", "eventC", "nC")

  # jamovi lifecycle guard: A user in jamovi cannot pass NULL data; during a
  # normal .run() cycle, jamovi always provides a data.frame (with at least one
  # row). The ONLY time self$data is NULL is during later internal phases like
  # image rendering or save/export, when jamovi actively clears it. In these
  # later stages, we rely purely on cached models. If a model is missing from
  # the cache, it means an error occurred during the .run() phase. We do not
  # need to calculate it again. Furthermore, we cannot calculate it anyway
  # because using NULL data would crash with a new, confusing error. Returning
  # NULL here safely aborts the attempt and preserves the original .run() error.
  if (is.null(data)) {
    return()
  }

  if (!hasRequiredVars(options, required)) {
    return()
  }

  if (options$method == "Peto" && options$sm != "OR") {
    jmvcore::reject(
      "\"Peto\" can only be used when \"Effect measure\" is \"Odds ratio (OR)\". Change \"Effect measure\" or \"Method\"." # nolint
    )
  }

  if (options$method == "SSW" && options$sm != "OR") {
    jmvcore::reject(
      "\"Sample size weighting\" can only be used when \"Effect measure\" is \"Odds ratio (OR)\". Change \"Effect measure\" or \"Method\"." # nolint
    )
  }

  numericVars <- c(
    options$eventE,
    options$nE,
    options$eventC,
    options$nC
  )
  data[numericVars] <- lapply(data[numericVars], jmvcore::toNumeric)

  level <- options$confidenceLevel / 100
  incr <- options$incr
  method.incr <- options$correctionMethod

  # Peto does not use a continuity correction. Although meta sets incr to zero
  # internally, explicitly force it here to align with the disabled UI.
  if (options$method == "Peto" || method.incr == "none") {
    incr <- 0
    method.incr <- "only0"
  }

  allstudies <- options$allstudies

  if (options$method == "Peto" || incr == 0 || options$sm == "RD") {
    # meta still reads allstudies for Peto. If TRUE, non-informative
    # rows can be carried further internally (e.g. undefined SEs become
    # Inf), but they still get zero useful weight and the pooled Peto
    # result is unchanged. For Peto this option should be FALSE. Since
    # we disable it in the UI but meta does not fully disable it
    # internally, force it off here to prevent meta from warning on
    # sparse data when the stored value is TRUE.
    #
    # The same truthfulness issue happens when incr is zero. In meta::metabin(),
    # allstudies=TRUE first marks double-zero / all-event studies as included,
    # but with no continuity correction their effect size or standard error is
    # still undefined. They do not contribute to the pooled estimate or increase
    # k, while the returned object still stores allstudies=TRUE. Force FALSE so
    # the stored model matches what actually contributed to the estimate.
    #
    # For RD, allstudies is not applicable. Leaving it TRUE would not change
    # the results, but force FALSE to keep the stored model aligned with the
    # disabled UI.
    allstudies <- FALSE
  }

  # Force MH.exact = TRUE when mhCorrection is disabled in the UI (non-MH or
  # incr == 0) so the stored model aligns with the UI.
  #
  # We intentionally keep mhCorrection enabled when model == "random" (just as
  # method == "MH" itself remains selectable). Under a random-effects-only
  # model, MH pooling only enters Q and Tau² when methodTau == "DL"
  # (Q.Cochrane = TRUE), but gating the checkbox on model and methodTau would
  # make a continuity-correction option flicker on and off whenever the user
  # changes the heterogeneity estimator—coupling two unrelated controls for a
  # nuance that warnBinMethodForRandom() already explains.
  mhExact <- !options$mhCorrection
  if (options$method != "MH" || incr == 0) {
    mhExact <- TRUE
  }

  args <- list(
    event.e = data[[options$eventE]],
    n.e = data[[options$nE]],
    event.c = data[[options$eventC]],
    n.c = data[[options$nC]],
    sm = options$sm,
    method = options$method,
    incr = incr,
    method.incr = method.incr,
    allstudies = allstudies,
    MH.exact = mhExact,
    common = options$model %in% c("both", "common"),
    random = options$model %in% c("both", "random"),
    method.tau = options$methodTau,
    method.random.ci = if (options$methodRandomCi == "both") {
      c("classic", "HK")
    } else {
      options$methodRandomCi
    },
    prediction = options$prediction && options$model %in% c("both", "random"),
    level = level,
    level.ma = level,
    level.predict = level,
    level.hetstat = level
  )

  if (!is.null(options$studyLabel)) {
    args$studlab <- data[[options$studyLabel]]
  }

  args
}


#' Relabel meta Warnings for the jamovi UI
#'
#' Replaces R argument names in warnings from `meta::metabin()` with the
#' matching MetaJam option label, so the advice can be followed in the UI.
#' `meta` still decides when to warn; other warnings pass through unchanged.
#' Derived analyses (`meta::metacum()` and `meta::metainf()`) refit internally
#' with `warn = FALSE`, so only `computeBinModel()` and
#' `computeBinSubgroupModels()` need this wrapper.
#'
#' @param expr An expression that calls `meta::metabin()`.
#' @return The value of `expr`.
#' @noRd
relabelBinWarnings <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      msg <- conditionMessage(w)
      if (grepl("Consider 'MH.exact = FALSE'", msg, fixed = TRUE)) {
        warning(
          sub(
            "'MH.exact = FALSE'",
            "enabling \"Continuity correction for Mantel-Haenszel pooling\"",
            msg,
            fixed = TRUE
          ),
          call. = FALSE
        )
        invokeRestart("muffleWarning")
      }
    }
  )
}


#' Warn About Random-Effects Method Choices
#'
#' Emits runtime warnings when the Mantel-Haenszel or Peto method is combined
#' with a random effects model, explaining how the random effects estimate
#' was actually computed.
#'
#' @param options The `self$options` object from a jamovi analysis.
#' @return `NULL` invisibly. Called for warning side effects only.
#' @noRd
warnBinMethodForRandom <- function(options) {
  if (!(options$model %in% c("both", "random"))) {
    return(invisible(NULL))
  }

  if (options$method == "MH") {
    warning(
      "The Mantel-Haenszel method is available only for the common effect ",
      "model; the inverse variance method was therefore used for the random ",
      "effects model. These random effects results are the same as those ",
      "obtained with \"Method\" set to \"Inverse variance\", with one ",
      "exception: when \"Heterogeneity estimator\" is set to ",
      "\"DerSimonian-Laird\", the Mantel-Haenszel estimator is used in ",
      "the calculation of Q and Tau\u00b2 (as in RevMan 5).",
      call. = FALSE
    )
  }

  if (options$method == "Peto") {
    warning(
      "For the random effects model, study-level effect sizes were first ",
      "calculated using the Peto method and then pooled using the inverse ",
      "variance method.",
      call. = FALSE
    )
  }

  invisible(NULL)
}
