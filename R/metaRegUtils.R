#' Initialize Meta-Regression Models
#'
#' Adds one group per block to the `metaRegModels` Array, sets dynamic
#' Group titles, and initializes one `bubblePlots` image item per eligible
#' continuous covariate. When required variables are missing or a block is
#' empty, a title-only placeholder is set on the text element (same pattern
#' as `initText()`).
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
  hasBubblePlots <- FALSE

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
    title <- paste0("Meta-Regression (Model ", i, ")")
    if (length(terms) > 0) {
      termStrings <- vapply(
        terms,
        function(t) jmvcore::stringifyTerm(t, raise = TRUE),
        character(1)
      )
      formulaPrefix <- if (options$metaRegIntercept) ": ~ " else ": ~ 0 + "
      title <- paste0(
        title,
        formulaPrefix,
        paste(termStrings, collapse = " + ")
      )
    }

    group$setTitle(title)

    # 3. Initialize one bubble plot per eligible continuous covariate.
    # `bubblePlots` uses `title: ""` so each plot carries its own
    # self-contained "Bubble Plot: ..." heading in a flat layout. Unlike
    # `subgroupModels` and `metaRegModels`, it omits `hideHeadingOnlyChild:
    # true` because it is redundant here: in jamovi CSS
    # (client/resultsview/main.css:906-913), `hideHeadingOnlyChild` does two
    # things when an Array has 0 or 1 items: (1) hides the Array heading
    # (`display: none`), which `title: ""` already makes unnecessary along with
    # annotations (client/resultsview/array.ts:119), and (2) removes the extra
    # 24px indentation on direct `Group` children — useful for Arrays of
    # `Group`s (`subgroupModels`, `metaRegModels`), but a no-op for an Array of
    # `Image`s (`bubblePlots`).
    #
    # In jamovi, a Group hides itself (including its heading) only when all of
    # its children are invisible (jmvcore/R/group.R:20-26,
    # client/resultsview/create.ts:162-177). Because `bubblePlots`'s .r.yaml
    # `visible` expression checks `metaRegCovs` globally across all blocks, an
    # empty `bubblePlots` Array in a factor-only or interaction-only block
    # would still report visible = TRUE. Setting it to FALSE here ensures
    # `group$visible` becomes FALSE when `metaRegSummary` is unchecked — both
    # hiding the empty model heading and letting `computeMetaRegModels()` skip
    # fitting blocks that have no visible output.
    covariates <- getBubbleCovariates(terms, options$metaRegCovs)
    if (length(covariates) == 0) {
      group$bubblePlots$setVisible(FALSE)
    } else {
      hasBubblePlots <- TRUE
    }
    for (covariate in covariates) {
      group$bubblePlots$addItem(key = covariate)
      group$bubblePlots$get(key = covariate)$setTitle(
        paste0("Bubble Plot: ", covariate)
      )
    }

    # 4. Set text placeholder when vars missing or block empty
    if (group$metaRegText$visible && (!hasVars || length(terms) == 0)) {
      group$metaRegText$setContent(asHtml(title = "Model Summary"))
    }
  }

  # Show a single INFO notice above Meta-Regression when the user enabled
  # Bubble plot with continuous covariates and non-empty models, yet no block
  # produced an eligible plot (e.g., all covariates are in interactions or
  # entered as polynomial terms without a linear main effect). Placed via
  # `modelsArray$setHeader()` rather than inside individual Groups so it stays
  # right above Meta-Regression without unhiding empty model Groups or forcing
  # `computeMetaRegModels()` to fit blocks with no visible output.
  if (
    hasVars &&
      options$bubblePlot &&
      length(options$metaRegCovs) > 0 &&
      sum(lengths(blocks)) > 0 &&
      !hasBubblePlots
  ) {
    notice <- jmvcore::Notice$new(
      options = options,
      name = "bubblePlotNotice",
      type = jmvcore::NoticeType$INFO
    )
    notice$setContent(
      paste(
        "No bubble plots were generated. Bubble plots require a Covariate",
        "included as a main effect without interactions; Factors, interaction",
        "terms, and polynomial terms without a linear main effect are not",
        "plotted."
      )
    )
    modelsArray$setHeader(notice)
  }

  invisible(NULL)
}


#' Compute Meta-Regression Models for All Blocks
#'
#' Iterates over `options$metaRegBlocks`, building a formula for each
#' block and calling `meta::metareg()`. Returns a list of models (`NULL`
#' entries for empty blocks, and for blocks with no visible output that
#' are not already cached). Cross-cycle caching is performed per-block via
#' the corresponding `metaRegText` results element.
#'
#' @param self The jamovi `self` object.
#' @return A list of `metareg` objects (`NULL` entries for empty blocks,
#'   and for blocks with no visible output that are not already cached), or
#'   `NULL` if the main model is not available.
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

    group <- modelsArray$get(key = i)

    # Cross-cycle cache (restored via clearWith)
    cached <- group$metaRegText$state
    if (!is.null(cached)) {
      models[[i]] <- cached
      next
    }

    # Skip blocks with no visible output (e.g., Summary is off and this block
    # has no eligible bubble plots, such as a factor-only or interaction-only
    # model). In jamovi, `group$visible` is FALSE only when every child inside
    # the block (`metaRegText` and `bubblePlots`) is invisible — relying on
    # `initMetaRegModels()` setting empty `bubblePlots` arrays to FALSE. If the
    # user later enables Summary, the skipped block has no cached state and is
    # fitted on demand.
    if (!group$visible) {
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
  data[options$metaRegFactors] <- lapply(
    data[options$metaRegFactors],
    asFactor
  )

  moderatorData <- data[moderators]
  names(moderatorData) <- jmvcore::toB64(moderators)
  model$data[names(moderatorData)] <- moderatorData

  for (i in missing) {
    terms <- blocks[[i]]
    validateFactorPolynomials(terms, options$metaRegFactors)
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


#' Render a Bubble Plot via meta::bubble()
#'
#' Draws a bubble plot for a single eligible continuous covariate in a
#' meta-regression model using `meta::bubble()` (which delegates to
#' `metafor::regplot()`). Other moderators in multivariable models are held at
#' their model-matrix column means (`colMeans(X)`). When the block also
#' includes polynomial powers of the covariate (e.g., `I(x^2)`), predictions
#' are computed via `predict()` so all powers of the covariate vary together
#' across the x-axis instead of holding higher-order columns at their means.
#'
#' Visual styling overrides `meta`'s defaults (bubble sizes, colors, band
#' fills, and line widths) to match `metafor::regplot()`'s default look for
#' better contrast and line hierarchy.
#'
#' @param self The jamovi `self` object.
#' @param key The model block key in `metaRegModels` (e.g.,
#'   `image$parent$parent$key`).
#' @param covariate The original jamovi variable name of the covariate to plot
#'   (e.g., `image$key`).
#' @return TRUE if the plot was successfully rendered, FALSE otherwise.
#' @noRd
renderBubblePlot <- function(self, key, covariate) {
  metaRegModel <- self$metaRegModels[[key]]
  options <- self$options

  if (is.null(metaRegModel)) {
    return(FALSE)
  }

  # Guard against covariates dropped by metafor during fitting due to
  # collinearity/redundancy; metafor already emits a warning in that case.
  varB64 <- jmvcore::toB64(covariate)
  if (!(varB64 %in% colnames(metaRegModel$X))) {
    return(FALSE)
  }

  b64Map <- metaRegModel$.metajam$b64Map

  args <- list(
    x = metaRegModel,
    covariate = varB64,
    xlab = covariate,
    regline = options$bubbleRegline,
    # Confidence and prediction bands are pointwise intervals centered on the
    # fitted regression line, so nest and suppress both when the regression
    # line is unchecked (matching jamovi's jmvplots scatterplot precedent,
    # where lineSE is nested under regLine). Guard explicitly in R because
    # meta::bubble() still draws CI/PI bands when regline = FALSE.
    ci = options$bubbleRegline && options$bubbleCi,
    prediction = options$bubbleRegline && options$bubblePrediction,
    studlab = options$bubbleStudyLabel,
    # metafor::regplot() draws its default grid 20% darker than the white
    # canvas ("#CCCCCC"; metafor/R/regplot.rma.r:89-90), leaving only a 5%
    # step over the 15% CI fill ("#D9D9D9"). Use "#A6A6A6" (35% gray) to keep
    # that same 20% step over the CI fill; although it matches the bubble fill,
    # the grid is thin, dotted, and drawn beneath the black-bordered bubbles
    # (and stays lighter than the 50% "#7F7F7F" reference line).
    grid = if (options$bubbleGrid) {
      "#A6A6A6"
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

  # In metafor::regplot(), `pred` either toggles the line (TRUE/FALSE) or
  # supplies custom predictions (a `predict.rma` object). In meta::bubble(),
  # `pred` defaults to `regline` (meta/R/bubble.R:230). Passing custom
  # predictions always draws the line (regplot.rma.r:111-119), so only compute
  # and set `args$pred` when `bubbleRegline` is checked.
  if (options$bubbleRegline) {
    polyPred <- buildBubblePolynomialPred(
      metaRegModel = metaRegModel,
      terms = options$metaRegBlocks[[key]],
      covariate = covariate
    )
    if (!is.null(polyPred)) {
      args$pred <- polyPred$pred
      args$xvals <- polyPred$xvals
    }
  }

  # Omit ref when checked so meta::bubble() inherits ma$null.effect (already
  # NA_real_ when nullEffectEnabled is off in single-group/correlation models).
  if (!options$bubbleRefline) {
    args$ref <- NA_real_
  }

  decodeB64Conditions(do.call(meta::bubble, args), b64Map)

  TRUE
}


#' Determine Eligible Continuous Covariates for Bubble Plots
#'
#' Selects the predictors in a model block that can be plotted reliably through
#' `meta::bubble()` / `metafor::regplot()`'s documented public API (`covariate`,
#' `pred`, `xvals`) without hidden layers or custom graphics:
#' - Factors are excluded because `regplot()` cannot display discrete
#'   categories as separate, unconnected estimates through its public API:
#'   - For 3+ level factors, `regplot()` natively plots one 0/1 indicator
#'     column at a time. This lumps all other categories together at `x = 0`
#'     and holds the remaining indicator columns at their sample means,
#'     producing combinations that do not represent actual categories.
#'     `metafor`'s polynomial workaround (`metafor/man/regplot.Rd:205-230`)
#'     recovers the category estimates, but connects unordered categories with
#'     straight segments and a continuous shaded band whose appearance changes
#'     arbitrarily with category order.
#'   - For 2-level factors with an intercept, endpoints at 0 and 1 are valid,
#'     yet `regplot()` still connects them across meaningless in-between
#'     values. Without an intercept, R gives the first factor one indicator
#'     column per level. If that factor has only two levels, it still encounters
#'     the same prediction problem as factors with 3+ levels.
#' - Covariates participating in interaction terms are excluded because holding
#'   an interaction column fixed at its mean draws a misleading slope, and
#'   multi-line interaction plots require custom rendering outside `regplot()`.
#' - Standalone higher-order terms without their linear main effect (e.g.,
#'   `I(x^2)` without `x`) are excluded because `x` is absent from the fitted
#'   model matrix.
#'
#' @param terms A model block's list of term character vectors from
#'   `metaRegBlocks`.
#' @param covariates Character vector of continuous covariates
#'   (`options$metaRegCovs`).
#' @return Character vector of eligible covariate names in block term order.
#' @noRd
getBubbleCovariates <- function(terms, covariates) {
  if (length(terms) == 0 || length(covariates) == 0) {
    return(character())
  }

  mainVars <- as.character(terms[lengths(terms) == 1])

  isInteraction <- vapply(
    terms,
    function(term) length(unique(term)) > 1,
    logical(1)
  )
  interactionVars <- unlist(terms[isInteraction], use.names = FALSE)

  setdiff(intersect(mainVars, covariates), interactionVars)
}


#' Build Polynomial Predictions for a Bubble Plot
#'
#' When a model block contains higher-order polynomial terms of `covariate`
#' (e.g., `I(x^2)`, `I(x^3)`), evaluates `predict()` along a smooth x-grid so
#' all powers of `covariate` vary together while all other model-matrix columns
#' remain at their sample means.
#'
#' @param metaRegModel A `metareg` object.
#' @param terms A model block's list of term character vectors from
#'   `metaRegBlocks`.
#' @param covariate The original jamovi variable name of the covariate.
#' @return A list with `pred` (a `list.rma` prediction object) and `xvals`, or
#'   `NULL` when `covariate` has no polynomial columns in `metaRegModel$X`.
#' @noRd
buildBubblePolynomialPred <- function(metaRegModel, terms, covariate) {
  # 1. Find higher-order polynomial terms of `covariate` (e.g., I(x^2), I(x^3))
  #    in `terms`, skipping any dropped by metafor for redundancy.
  isPolyTerm <- vapply(
    terms,
    function(term) length(term) >= 2 && all(term == covariate),
    logical(1)
  )
  if (!any(isPolyTerm)) {
    return(NULL)
  }

  varB64 <- jmvcore::toB64(covariate)
  powers <- lengths(terms[isPolyTerm])
  names(powers) <- vapply(
    powers,
    function(k) jmvcore::composeTerm(rep(varB64, k)),
    character(1)
  )

  modelMatrix <- metaRegModel$X
  powers <- powers[names(powers) %in% colnames(modelMatrix)]
  if (length(powers) == 0) {
    return(NULL)
  }

  # 2. Build a smooth x-grid across the covariate's observed range, matching
  #    metafor::regplot()'s 1000-point grid and 4% padding
  #    (regplot.rma.r:402-406) so curves align wall-to-wall with linear plots.
  xi <- modelMatrix[, varB64]
  pad <- 0.04 * (max(xi) - min(xi))
  xs <- seq(min(xi) - pad, max(xi) + pad, length.out = 1000)

  # 3. Build the prediction matrix: start by holding every model column at
  #    its sample mean (matching regplot.rma.r:414), then replace `covariate`
  #    and all of its polynomial powers so they vary together across `xs`.
  newMods <- matrix(
    colMeans(modelMatrix),
    nrow = length(xs),
    ncol = ncol(modelMatrix),
    byrow = TRUE,
    dimnames = list(NULL, colnames(modelMatrix))
  )
  powers <- c(stats::setNames(1, varB64), powers)
  for (colName in names(powers)) {
    newMods[, colName] <- xs^powers[[colName]]
  }

  # Drop the intercept column when `int.incl` is TRUE; predict.rma() expects
  # moderator columns only when named and adds the intercept itself
  # (predict.rma.r:215-222, 260-263; regplot.rma.r:417-418).
  if (isTRUE(metaRegModel$int.incl)) {
    newMods <- newMods[, -1, drop = FALSE]
  }

  # 4. Predict fitted values and intervals along `xs` (inherits the model's
  #    confidence level, already set by `meta::metareg()`).
  pred <- stats::predict(metaRegModel, newmods = newMods)
  list(pred = pred, xvals = xs)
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


#' Validate That Polynomial Terms Are Not Applied to Factors
#'
#' Jamovi's Model Builder (`higherOrders: true`) shares a single predictor
#' Supplier for Covariates and Factors, allowing users to create polynomial
#' terms on a Factor (e.g., `I(factor^2)` or `I(factor^2):cov`). R cannot raise
#' a factor to a power (`'^' not meaningful for factors`), which turns the
#' column into `NA`s and causes `meta::metareg()` to fail with a cryptic error.
#' Reject such terms up front with a clear user-facing message.
#'
#' @param terms A model block's list of term character vectors from
#'   `metaRegBlocks`.
#' @param factors Character vector of categorical factor names
#'   (`options$metaRegFactors`).
#' @return `NULL` invisibly, or stops via `jmvcore::reject()`.
#' @noRd
validateFactorPolynomials <- function(terms, factors) {
  if (length(factors) == 0) {
    return(invisible(NULL))
  }

  for (term in terms) {
    factorPolys <- intersect(term[duplicated(term)], factors)
    if (length(factorPolys) > 0) {
      jmvcore::reject(
        paste(
          "Polynomial terms cannot be applied to Factors.",
          'Please remove the polynomial term for "{}".'
        ),
        code = NULL,
        factorPolys[1]
      )
    }
  }

  invisible(NULL)
}
