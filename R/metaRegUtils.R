#' Initialize Meta-Regression Models
#'
#' Adds one group per block to the `metaRegModels` Array and sets
#' dynamic Group titles. When required variables are missing or a
#' block is empty, a title-only placeholder is set on the text
#' element (same pattern as `initText()`).
#'
#' @param self The jamovi `self` object.
#' @param requiredVars Character vector of option names that must be
#'   assigned for the model to compute.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
initMetaRegModels <- function(self, requiredVars) {
  modelsArray <- self$results$metaRegModels
  options <- self$options
  blocks <- options$metaRegBlocks
  hasVars <- hasRequiredVars(options, requiredVars)

  # TODO: We suspect that initializing a large number of items (e.g., 50) via
  # `addItem` might be a performance bottleneck due to R6 cloning overhead and
  # UI rendering time. We should verify this performance claim in the future. If
  # large arrays of models cause significant lag, we may need to discuss this
  # issue with the jamovi authors.
  for (i in seq_along(blocks)) {
    # 1. Initialize array items
    modelsArray$addItem(key = i)
    group <- modelsArray$get(key = i)
    terms <- blocks[[i]]

    # 2. Build and set group title
    if (length(terms) == 0) {
      title <- paste0("Meta-Regression - Model ", i)
    } else {
      termStrings <- vapply(
        terms,
        function(t) jmvcore::stringifyTerm(t, raise = TRUE),
        character(1)
      )
      title <- paste0(
        "Meta-Regression - Model ",
        i,
        ": ~ ",
        paste(termStrings, collapse = " + ")
      )
    }

    group$setTitle(title)

    # 3. Set text placeholder when vars missing or block empty
    if (group$metaRegText$visible && (!hasVars || length(terms) == 0)) {
      group$metaRegText$setContent(asHtml(title = "Model Summary"))
    }
  }

  invisible(NULL)
}


#' Compute Meta-Regression Models for All Blocks
#'
#' Iterates over `options$metaRegBlocks`, building a formula for each
#' block and calling `meta::metareg()`. Returns a list of models
#' (NULL entries for empty blocks). Cross-cycle caching is performed
#' per-block via the corresponding `metaRegText` results element.
#'
#' @param self The jamovi `self` object.
#' @return A list of `metareg` objects (NULL entries for empty blocks),
#'   or `NULL` if the main model is not available.
#' @noRd
computeMetaRegModels <- function(self) {
  blocks <- self$options$metaRegBlocks

  # Early exit if no meta-regression blocks are defined. We check this first to
  # avoid forcing the active binding for `self$model` when no models will be
  # computed.
  if (sum(lengths(blocks)) == 0) {
    return()
  }

  options <- self$options
  modelsArray <- self$results$metaRegModels
  models <- vector("list", length(blocks))
  missing <- integer()

  # We must restore cached meta-regression models BEFORE entering the
  # calculation path. If a model is missing from the cache during later
  # lifecycle phases (e.g., image rendering or save/export), it means its
  # calculation failed during the .run() phase and threw an error. In these
  # later phases, jamovi clears self$data and it becomes NULL. If we attempted
  # to recalculate the missing model with NULL data, it would crash with a new,
  # confusing error that masks the original .run() failure. To prevent this, we
  # explicitly check if data is NULL below and safely abort, ensuring the true
  # error is shown.
  for (i in seq_along(blocks)) {
    terms <- blocks[[i]]
    if (length(terms) == 0) {
      next
    }

    cacheElement <- modelsArray$get(key = i)$metaRegText

    # Cross-cycle cache (restored via clearWith)
    cached <- cacheElement$state
    if (!is.null(cached)) {
      models[[i]] <- cached
      next
    }

    missing <- c(missing, i)
  }

  if (length(missing) == 0) {
    return(models)
  }

  model <- self$model
  if (is.null(model)) {
    return(models)
  }

  data <- self$data
  # jamovi lifecycle guard: A user in jamovi cannot pass NULL data; during a
  # normal .run() cycle, jamovi always provides a data.frame (with at least
  # one row). The ONLY time self$data is NULL is during later internal phases
  # like image rendering or save/export, when jamovi actively clears it. In
  # these later stages, we rely purely on cached models. If a model is missing
  # from the cache, it means an error occurred during the .run() phase. We do
  # not need to calculate it again. Furthermore, we cannot calculate it anyway
  # because using NULL data would crash with a new, confusing error. Returning
  # the partially restored cache here safely aborts the attempt and preserves
  # the original .run() error.
  if (is.null(data)) {
    return(models)
  }

  # Only selected moderators are appended to the cached meta object. They are
  # stored under B64 names so formula construction handles non-syntactic column
  # names safely and user columns cannot collide with meta's internal
  # dot-prefixed columns.
  moderators <- c(options$metaRegCovs, options$metaRegFactors)
  b64Map <- buildB64Map(moderators)

  data[options$metaRegCovs] <- lapply(
    data[options$metaRegCovs],
    jmvcore::toNumeric
  )

  moderatorData <- data[moderators]
  names(moderatorData) <- jmvcore::toB64(moderators)
  model$data[names(moderatorData)] <- moderatorData

  for (i in missing) {
    terms <- blocks[[i]]
    cacheElement <- modelsArray$get(key = i)$metaRegText

    termsB64 <- lapply(terms, jmvcore::toB64)
    composed <- jmvcore::composeTerms(termsB64)
    formula <- stats::as.formula(paste("~", paste(composed, collapse = " + ")))

    models[[i]] <- decodeB64Conditions(
      meta::metareg(
        model,
        formula,
        intercept = options$metaRegIntercept
      ),
      b64Map
    )

    models[[i]]$.metajam <- list(b64Map = b64Map)

    # meta::metareg is an S3 generic. R's S3 dispatch injects the local
    # execution environment (which in Jamovi contains the heavy R6 `self`
    # wrapper) into the formula as `.GenericCallEnv`. This causes the Jamovi
    # `self` object to be serialized alongside the model, massively bloating the
    # save state. We sever this link by zeroing out the formula environments.
    if (!is.null(models[[i]]$formula.mods)) {
      environment(models[[i]]$formula.mods) <- baseenv()
    }
    if (!is.null(models[[i]]$.meta$formula)) {
      environment(models[[i]]$.meta$formula) <- baseenv()
    }
    # Prevent future do.call() paths from caching the full source model in the
    # call.
    models[[i]]$.meta$call <- NULL

    # Cache for next cycle
    cacheElement$setState(models[[i]])
  }

  models
}


#' Populate Meta-Regression Text for All Models
#'
#' Called from `.run()` after `hasRequiredVars()` has passed.
#' Guards per block: skips when hidden, already filled (clearWith
#' cache hit), or block model is NULL. Unlike other populate
#' functions, the NULL check here is NOT redundant — it handles
#' empty blocks where the user has not added any terms yet.
#'
#' @param self The jamovi `self` object.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
populateMetaRegTexts <- function(self) {
  modelsArray <- self$results$metaRegModels
  options <- self$options

  for (i in seq_along(options$metaRegBlocks)) {
    textResult <- modelsArray$get(key = i)$metaRegText

    if (!textResult$visible || textResult$isFilled()) {
      next
    }

    metaRegModel <- self$metaRegModels[[i]]
    if (is.null(metaRegModel)) {
      next
    }

    scaleLabel <- getMetaRegScaleLabel(metaRegModel)
    b64Map <- metaRegModel$.metajam$b64Map

    # metafor's print methods build the "Model Results" table from
    # rownames(x$beta) before fixed-width printing. Decode these names before
    # summary() is captured so table alignment is calculated from displayed
    # names, not internal B64 names. Source checkpoints:
    # - metafor/R/print.rma.uni.r: lines 240-247
    # - metafor/R/print.rma.glmm.r: lines 133-138
    # - metafor/R/print.rma.mv.r: lines 396-403
    rownames(metaRegModel$beta) <- decodeB64(
      rownames(metaRegModel$beta),
      b64Map
    )
    rownames(metaRegModel$beta)[
      rownames(metaRegModel$beta) == "intrcpt"
    ] <- "Intercept"

    textResult$setContent(
      asHtml(
        summary(metaRegModel),
        cat(
          "\nNote: Estimates and confidence intervals are on the",
          scaleLabel,
          "scale."
        ),
        title = "Model Summary"
      )
    )
  }

  invisible(NULL)
}


#' Render the Bubble Plot via meta::bubble()
#'
#' Draws a bubble plot for a meta-regression model using `meta::bubble()`.
#' By default, `meta::bubble()` plots a single chart against the first
#' non-intercept column of the fitted model matrix (`x$X`), holding any other
#' model-matrix columns at their means. Visual styling overrides `meta`'s
#' defaults (bubble sizes, colors, band fills, and line widths) to match
#' `metafor::regplot()`'s default look for better contrast and line hierarchy.
#'
#' @param self The jamovi `self` object.
#' @param key The jamovi array item key (e.g., `image$parent$key`).
#' @return TRUE if the plot was successfully rendered, FALSE otherwise.
#' @noRd
renderBubblePlot <- function(self, key) {
  metaRegModel <- self$metaRegModels[[key]]
  options <- self$options

  if (is.null(metaRegModel)) {
    return(FALSE)
  }

  b64Map <- metaRegModel$.metajam$b64Map

  args <- list(
    x = metaRegModel,
    regline = options$bubbleRegline,
    # Confidence and prediction bands are pointwise intervals centered on the
    # fitted regression line, so nest and suppress both when the regression
    # line is unchecked (matching jamovi's jmvplots scatterplot precedent,
    # where lineSE is nested under regLine). Guard explicitly in R because
    # meta::bubble() still draws CI/PI bands when regline = FALSE.
    ci = options$bubbleRegline && options$bubbleCi,
    prediction = options$bubbleRegline && options$bubblePrediction,
    studlab = options$bubbleStudyLabel,
    # metafor::regplot()'s default when grid = TRUE is .coladj(par("bg", "fg"),
    # dark = c(0.2, -0.6), light = c(-0.2, 0.6))
    # (metafor/R/regplot.rma.r:89-90), which evaluates to "#CCCCCC" (20% gray
    # from white). Against regplot()'s CI fill ("#D9D9D9", 15% gray, matched
    # below), "#CCCCCC" nearly disappears inside the CI band; we intentionally
    # darken it to "#B3B3B3" (30% gray) so grid lines stay continuously visible
    # across white, the PI band ("#F2F2F2"), and the CI band ("#D9D9D9") while
    # remaining lighter than the "#7F7F7F" reference line and black dotted PI
    # bounds.
    grid = if (options$bubbleGrid) {
      "#B3B3B3"
    } else {
      FALSE
    },
    # Passing a list to legend requires metafor >= 5.0-1
    # (metafor/R/regplot.rma.r:734-741). Remove the metafor pin from
    # DESCRIPTION Remotes once minApp is raised to jamovi 28 (whose 2026-05-11
    # snapshot already includes metafor 5.0-1).
    legend = if (options$bubbleLegend) {
      list(
        x = options$bubbleLegendPos,
        cex = options$bubbleLegendCex / 100
      )
    } else {
      FALSE
    },
    # Styling overrides to match metafor::regplot()'s defaults via
    # meta::bubble()'s named formatting lists (?meta-formatting), overriding
    # only elements that differ from meta 9.1 (min.cex, col$col, col$line, lty,
    # lwd$ci, and lwd$predict already match). In meta 9.1
    # (meta/R/meta-aux.R:1535-1542, 1902-1906, 1974-1980), col.ref =
    # "lightgray" (lwd.ref = 1) has low contrast against fill.ci and nearly
    # disappears when prediction = TRUE because the semi-transparent fill.ci
    # and fill.predict stack and darken the CI band; lwd = 1 also leaves the
    # regression line the same width as CI, PI, and reference lines.
    #
    # Source checkpoints in metafor/R/regplot.rma.r (hex colors are .coladj()
    # evaluated on a white canvas with black foreground — 5%, 15%, 35%, and 50%
    # gray from white; metafor/R/misc.func.hidden.r:2161-2189):
    # - line 4:   plim = c(0.5, 3) -> max.cex = 3
    # - line 58:  bg = .coladj(..., light = -0.35) -> bg = "#A6A6A6"
    # - line 100: shadecol = .coladj(..., -0.15 / -0.05)
    #             -> fill$ci = "#D9D9D9", fill$predict = "#F2F2F2"
    # - line 129: lcol = c(fg, fg, fg, .coladj(..., -0.5))
    #             -> col$ci = col$predict = "black", col$ref = "#7F7F7F"
    # - line 149: lwd = c(3, 1, 1, 2) -> lwd$lwd = 3, lwd$ref = 2
    max.cex = 3,
    bg = "#A6A6A6",
    lwd = list(
      lwd = 3,
      ref = 2
    ),
    col = list(
      ci = "black",
      predict = "black",
      ref = "#7F7F7F"
    ),
    fill = list(
      ci = "#D9D9D9",
      predict = "#F2F2F2"
    )
  )

  xlab <- buildBubbleXlab(metaRegModel, b64Map)
  if (!is.null(xlab)) {
    args$xlab <- xlab
  }

  # Omit ref when checked so meta::bubble() inherits ma$null.effect (already
  # NA_real_ when nullEffectEnabled is off in single-group/correlation models).
  if (!options$bubbleRefline) {
    args$ref <- NA_real_
  }

  decodeB64Conditions(do.call(meta::bubble, args), b64Map)

  TRUE
}


#' Build the X-Axis Label for a Bubble Plot
#'
#' Selects the first non-intercept column of the fitted model matrix
#' (`metaRegModel$X`), matching `meta::bubble.metareg()`'s default covariate
#' choice, and decodes B64 variable names back to their original jamovi names.
#' Omits `meta::bubble()`'s `"Covariate "` prefix so the label matches
#' `metafor::regplot()` and standard publication axis labels.
#'
#' Source checkpoints in `meta/R/bubble.R`:
#' - lines 362-373 select the first non-intercept column of `colnames(x$X)`
#' - lines 536-542 build the default `xlab` from that column name
#'
#' @param metaRegModel A `metareg` object.
#' @param b64Map Named character vector from `buildB64Map()`.
#' @return A decoded x-axis label, or `NULL` if the model has no non-intercept
#'   covariate columns.
#' @noRd
buildBubbleXlab <- function(metaRegModel, b64Map) {
  covarNames <- colnames(metaRegModel$X)
  if (isTRUE(metaRegModel$int.incl)) {
    covarNames <- covarNames[-1]
  }

  if (length(covarNames) == 0) {
    return()
  }

  decodeB64(covarNames[1], b64Map)
}


#' Get Scale Label for Meta-Regression Output
#'
#' Returns a human-readable label describing the scale of the regression
#' estimates (e.g., "Log Odds Ratio", "Standardised Mean Difference"). Works
#' with any standard meta analysis type (metacont, metabin, metaprop, metarate,
#' metainc, etc.).
#'
#' Since backtransf is always FALSE, xlab_meta never returns "".
#'
#' NOTE: xlab_meta labels standard sm values directly. If MetaJam later adds a
#' non-standard effect measure, define its analysis-scale label explicitly
#' rather than passing func.transf / func.backtransf to xlab_meta; for an
#' unknown sm, those arguments only trigger its technical fallback labeling.
#'
#' @param metaRegModel A `metareg` object.
#' @return A character string label.
#' @noRd
getMetaRegScaleLabel <- function(metaRegModel) {
  meta:::xlab_meta(metaRegModel$.meta$x$sm, backtransf = FALSE)
}
