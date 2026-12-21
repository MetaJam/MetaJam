#' Compute Trim-and-Fill Model
#'
#' Analysis-agnostic: works with any `meta` object. The trim-and-fill object is
#' a plain list (class metagen/meta/trimfill), `trimfill()` internally sets
#' `$call <- NULL`, so there are no environment/closure leaks — `stripModel()`
#' is not needed.
#'
#' @param self The jamovi `self` object.
#' @return The trim-and-fill model or NULL if base model is not ready.
#' @noRd
computeTrimFillModel <- function(self) {
  # Cross-cycle cache (restored via clearWith)
  cached <- self$results$trimFillText$state
  if (!is.null(cached)) {
    return(cached$value)
  }

  if (is.null(self$model)) {
    return()
  }

  options <- self$options

  side <- if (options$trimFillSide == "auto") {
    NULL
  } else if (options$trimFillSide == "left") {
    TRUE
  } else if (options$trimFillSide == "right") {
    FALSE
  }

  # Cache for next cycle
  cacheModel(
    self$results$trimFillText,
    meta::trimfill(
      self$model,
      left = side,
      type = options$trimFillEstimator,
      ma.common = options$trimFillIterationModel == "common",
      common = options$trimFillPoolingModel %in% c("both", "common"),
      random = options$trimFillPoolingModel %in% c("both", "random"),
      # meta::trimfill() inherits prediction = x$prediction from the base model
      # (meta/R/trimfill.R:182). Guard it on trimFillPoolingModel so a
      # common-effect-only trim-and-fill pooling model never prints a
      # random-effects prediction interval when the main model has prediction
      # enabled. Known trade-off: when the main model is common-only,
      # self$model$prediction is forced FALSE, so trim-and-fill cannot display a
      # prediction interval even if its own pooling model includes random
      # effects. We accept this minor limitation rather than (1) forcing
      # prediction = FALSE unconditionally (which would drop PI output for
      # random/both users), (2) adding a dedicated trim-and-fill prediction
      # toggle (overengineering for a rarely reported interval on imputed
      # studies), or (3) enabling the main Prediction interval option under
      # model == "common" (which would contradict a common-only main analysis or
      # leave a main-section toggle visibly doing nothing to the main output).
      prediction = self$model$prediction &&
        options$trimFillPoolingModel %in% c("both", "random")
    )
  )
}


#' Populate the Asymmetry Test Summary
#'
#' Runs `meta::metabias()` and renders the output as HTML, including
#' Pustejovsky/SMD and Deeks/DOR validation.
#'
#' Called from `.run()` after `hasRequiredVars()` has passed. Skips when
#' hidden or already filled (`clearWith` cache hit). When the model is `NULL`,
#' writes a title-only placeholder so stale HTML from an earlier run is
#' cleared.
#'
#' @param self The jamovi `self` object.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
populateAsymmetryTestText <- function(self) {
  textResult <- self$results$asymmetryTestText
  options <- self$options
  methodBias <- options$asymmetryMethod

  if (!textResult$visible || textResult$isFilled()) {
    return(invisible(NULL))
  }

  model <- self$model
  if (is.null(model)) {
    textResult$setContent(asHtml(title = getAsymmetryTestTitle(methodBias)))
    return(invisible(NULL))
  }

  if (methodBias == "Pustejovsky" && options$sm != "SMD") {
    jmvcore::reject(
      "The Pustejovsky and Rodgers test is only available when the effect measure is standardised mean difference (SMD)." # nolint
    )
  }

  if (methodBias == "Deeks" && options$sm != "DOR") {
    jmvcore::reject(
      "The Deeks test is only available when the effect measure is diagnostic odds ratio (DOR)." # nolint
    )
  }

  # Wrap both meta::metabias() and print(biasResult) in collectNotices()
  # because some warnings (e.g., k < 3) are emitted when printing rather than
  # during meta::metabias(). Cache notices via cacheNotices() in
  # `asymmetryTestText$state` (synchronized with its existing clearWith).
  args <- list(x = model, k.min = 3)
  if (methodBias != "auto") {
    args$method.bias <- methodBias
  }
  collected <- collectNotices({
    biasResult <- do.call(meta::metabias, args)

    title <- getAsymmetryTestTitle(
      if (length(biasResult$method.bias) == 1) {
        biasResult$method.bias
      } else {
        methodBias
      }
    )

    asHtml(
      print(biasResult),
      title = title,
      modifier = function(out) {
        if (
          length(out) > 1 &&
            (grepl("test of funnel plot asymmetry$", out[1]) ||
              grepl("diagnostic odds ratios$", out[1]))
        ) {
          return(out[-c(1, 2)])
        }

        out
      }
    )
  })

  cacheNotices(textResult, collected$notices)
  textResult$setContent(collected$value)

  invisible(NULL)
}


#' Populate the Trim-and-Fill Analysis Summary
#'
#' Called from `.run()` after `hasRequiredVars()` has passed.
#' Skips when hidden or already filled (`clearWith` cache hit). When the
#' trim-and-fill model is `NULL` (for example, `k <= 2`), writes a title-only
#' placeholder so stale HTML from an earlier run is cleared.
#'
#' @param self The jamovi `self` object.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
populateTrimFillText <- function(self) {
  textResult <- self$results$trimFillText
  if (!textResult$visible || textResult$isFilled()) {
    return(invisible(NULL))
  }

  title <- "Trim-and-Fill Analysis Summary"
  model <- self$trimFillModel
  if (is.null(model)) {
    textResult$setContent(asHtml(title = title))
    return(invisible(NULL))
  }

  textResult$setContent(asHtml(summary(model), title = title))

  invisible(NULL)
}


#' Populate the LFK Index Summary
#'
#' Runs `metasens::lfkindex()` and renders the output as HTML.
#'
#' Called from `.run()` after `hasRequiredVars()` has passed. Skips when
#' hidden or already filled (`clearWith` cache hit). When the model is `NULL`,
#' writes a title-only placeholder so stale HTML from an earlier run is
#' cleared.
#'
#' @param self The jamovi `self` object.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
populateLfkIndexText <- function(self) {
  textResult <- self$results$lfkIndexText
  if (!textResult$visible || textResult$isFilled()) {
    return(invisible(NULL))
  }

  title <- "LFK Index"
  model <- self$model
  if (is.null(model)) {
    textResult$setContent(asHtml(title = title))
    return(invisible(NULL))
  }

  # Collect any notices from metasens::lfkindex() (e.g., warnings for dropped
  # missing observations) and cache them via cacheNotices() in
  # `lfkIndexText$state` (synchronized with its existing clearWith).
  collected <- collectNotices(metasens::lfkindex(model))
  cacheNotices(textResult, collected$notices)

  textResult$setContent(
    asHtml(
      print(collected$value),
      title = title,
      modifier = function(out) {
        if (length(out) > 0 && trimws(out[1]) == "LFK index test") {
          out[-c(1, 2)]
        } else {
          out
        }
      }
    )
  )

  invisible(NULL)
}


#' Render Funnel Plot for Publication Bias
#'
#' Draws a standard or contour-enhanced funnel plot using `meta::funnel()`.
#' When contour-enhanced, a legend is added with custom p-value labels
#' using correct statistical notation (strict `<` on lower bound,
#' `\u2264` on upper bound), including the white non-significant region.
#'
#' Known trade-off (also applies to `renderTrimFillFunnelPlot()`): for `PLOGIT`
#' near 0 or 1 and `ZCOR` near +/-1, `meta::funnel()` can still produce uneven
#' x-axis ticks (`guido-s/meta#127`). MetaJam intentionally omits a custom `at`
#' ticks control to keep the UI simple; reconsider adding one only if users
#' request manual tick overrides.
#'
#' @param self The jamovi `self` object.
#' @return TRUE if the plot was successfully rendered, FALSE otherwise.
#' @noRd
renderFunnelPlot <- function(self) {
  model <- self$model
  options <- self$options

  if (is.null(model)) {
    return(FALSE)
  }

  useContour <- options$funnelContour &&
    (!inherits(
      model,
      c("metamean", "metaprop", "metarate", "metacor")
    ) ||
      !is.na(model$null.effect))

  # Override meta's grayscale palette (bg = "darkgray", col.contour =
  # c("gray80", "gray70", "gray60")), where "darkgray" blends into the darker
  # significance bands. Lightening the contours to gray90/80/70 keeps monotonic
  # white-to-dark grading for smaller p-values while darkening points to gray40
  # preserves contrast against gray70 and keeps black circle outlines distinct
  # on overlapping points (unlike metafor's solid pch = 19 dots).
  if (useContour) {
    fun <- meta::funnel(
      model,
      type = "contour",
      studlab = options$funnelStudyLabel,
      bg = "gray40",
      col.contour = c("gray90", "gray80", "gray70")
    )

    if (options$funnelLegend) {
      # Custom labels: strict < on lower bound, <= on upper bound,
      # matching meta's rendering (boundary -> more-significant band)
      contour_labels <- c(
        "p > 0.10",
        "0.05 < p \u2264 0.10",
        "0.01 < p \u2264 0.05",
        "p \u2264 0.01"
      )
      contour_colors <- c("white", fun$col.contour)

      # We use pch=22 (filled square symbol) instead of fill= so that
      # the legend style matches the trim-and-fill funnel plot, which
      # must use pch= to combine contour squares with study-shape
      # circles in a single legend call. This is consistent with how
      # metafor renders its funnel legend (pch=22, pt.cex=2).
      # col= sets the square border color (with fill=, the border
      # was black by default via the `border` param).
      # By default, pt.cex = cex and scales automatically. Since we explicitly
      # override pt.cex, it will not automatically scale with cex. Therefore,
      # we must manually multiply the custom pt.cex values by the scale factor
      # (cex) to keep symbols proportional and avoid box overflow.
      scale <- options$funnelLegendCex / 100
      graphics::legend(
        options$funnelLegendPos,
        legend = contour_labels,
        pch = rep(22, 4),
        col = rep("black", 4),
        pt.bg = contour_colors,
        pt.cex = rep(2, 4) * scale,
        bg = "white",
        cex = scale,
        # Add slight breathing room (default is 1.0)
        x.intersp = 1.2,
        y.intersp = 1.2
      )
    }
  } else {
    meta::funnel(
      model,
      studlab = options$funnelStudyLabel,
      bg = "gray40"
    )
  }

  TRUE
}


#' Render the Asymmetry Test Plot
#'
#' Draws the radial/scatter plot produced by `meta::metabias(plotit = TRUE)`.
#' Handles the same validations as `populateAsymmetryTestText`.
#'
#' @param self The jamovi `self` object.
#' @return TRUE if the plot was successfully rendered, FALSE otherwise.
#' @noRd
renderAsymmetryPlot <- function(self) {
  model <- self$model
  methodBias <- self$options$asymmetryMethod

  if (is.null(model)) {
    return(FALSE)
  }

  if (
    !(methodBias %in%
      c("auto", "Egger", "Begg", "Thompson", "Harbord", "Deeks"))
  ) {
    return(FALSE)
  }

  if (methodBias == "Deeks" && self$options$sm != "DOR") {
    jmvcore::reject(
      "The Deeks test is only available when the effect measure is diagnostic odds ratio (DOR)." # nolint
    )
  }

  args <- list(x = model, plotit = TRUE, k.min = 3)
  if (methodBias != "auto") {
    args$method.bias <- methodBias
  }
  do.call(meta::metabias, args)

  TRUE
}


#' Render Trim-and-Fill Analysis Funnel Plot
#'
#' Draws a funnel plot for the trim-and-fill model, showing both original and
#' imputed (filled) studies. Builds a dynamic legend that always shows the
#' shape distinction (observed vs imputed), and prepends contour-band items
#' when contour-enhanced mode is active. Uses `pch` for all legend items
#' (squares for contour bands, circles for study shapes) so they align on the
#' same column.
#'
#' @param self The jamovi `self` object.
#' @return TRUE if the plot was successfully rendered, FALSE otherwise.
#' @noRd
renderTrimFillFunnelPlot <- function(self) {
  model <- self$trimFillModel
  if (is.null(model)) {
    return(FALSE)
  }

  opts <- self$options
  useContour <- opts$trimFillFunnelContour &&
    (!inherits(
      self$model,
      c("metamean", "metaprop", "metarate", "metacor")
    ) ||
      !is.na(self$model$null.effect))

  # Use the same gray40 / gray90-80-70 palette rationale as renderFunnelPlot().
  if (useContour) {
    fun <- meta::funnel(
      model,
      type = "contour",
      studlab = opts$trimFillFunnelStudyLabel,
      # meta uses pch=1 for imputed trim-fill studies, making them
      # transparent. Use pch=21 for both study types so bg controls the fill:
      # observed is gray40, while imputed stays white over contours.
      pch = 21,
      bg = ifelse(model$trimfill, "white", "gray40"),
      col.contour = c("gray90", "gray80", "gray70")
    )
  } else {
    meta::funnel(
      model,
      studlab = opts$trimFillFunnelStudyLabel,
      # meta uses pch=1 for imputed trim-fill studies, making them
      # transparent. Use pch=21 for both study types so bg controls the fill:
      # observed is gray40, while imputed stays white.
      pch = 21,
      bg = ifelse(model$trimfill, "white", "gray40")
    )
  }

  if (opts$trimFillFunnelLegend) {
    # Shape items: always present for trim-and-fill plots
    shape_labels <- c("Observed Studies", "Imputed Studies")
    shape_pch <- c(21, 21)
    shape_col <- c("black", "black")
    shape_pt_bg <- c("gray40", "white")

    if (useContour) {
      # Combined legend: shapes + contour bands in one legend call.
      # pch=22 (filled square symbol, matching metafor's approach with
      # pt.cex=2) for contour items so all items align on the same
      # point column alongside the study-shape circles.
      # By default, pt.cex = cex and scales automatically. Since we explicitly
      # override pt.cex, it will not automatically scale with cex. Therefore,
      # we must manually multiply the custom pt.cex values by the scale factor
      # (cex) to keep symbols proportional and avoid box overflow.
      contour_labels <- c(
        "p > 0.10",
        "0.05 < p \u2264 0.10",
        "0.01 < p \u2264 0.05",
        "p \u2264 0.01"
      )
      contour_colors <- c("white", fun$col.contour)
      scale <- opts$trimFillFunnelLegendCex / 100
      graphics::legend(
        opts$trimFillFunnelLegendPos,
        legend = c(shape_labels, contour_labels),
        pch = c(shape_pch, rep(22, 4)),
        col = c(shape_col, rep("black", 4)),
        pt.bg = c(shape_pt_bg, contour_colors),
        pt.cex = c(1, 1, rep(2, 4)) * scale,
        bg = "white",
        cex = scale,
        # Add slight breathing room (default is 1.0)
        x.intersp = 1.2,
        y.intersp = 1.2
      )
    } else {
      # Shape items only
      graphics::legend(
        opts$trimFillFunnelLegendPos,
        legend = shape_labels,
        pch = shape_pch,
        col = shape_col,
        pt.bg = shape_pt_bg,
        bg = "white",
        cex = opts$trimFillFunnelLegendCex / 100,
        # Add slight breathing room (default is 1.0)
        x.intersp = 1.2,
        y.intersp = 1.2
      )
    }
  }

  TRUE
}


#' Render DOI Plot
#'
#' Draws a DOI plot using `metasens::doiplot()` with the base meta object.
#' Suppresses the built-in legend (`lfkindex = FALSE`) and renders a custom
#' `legend()` call with user-controlled position and size, following the same
#' pattern as the funnel plot legend.
#'
#' @param self The jamovi `self` object.
#' @return TRUE if the plot was successfully rendered, FALSE otherwise.
#' @noRd
renderDoiPlot <- function(self) {
  model <- self$model
  if (is.null(model)) {
    return(FALSE)
  }

  opts <- self$options

  # Calculate LFK index once
  lfk <- metasens::lfkindex(model)

  # Draw the DOI plot without its internal legend
  metasens::doiplot(lfk, lfkindex = FALSE)

  # Add our own legend with size control
  if (opts$doiPlotLegend) {
    graphics::legend(
      opts$doiPlotLegendPos,
      legend = paste("LFK index", round(lfk$lfkindex, 2)),
      bg = "white",
      cex = opts$doiPlotLegendCex / 100
    )
  }

  TRUE
}


#' Get the Publication Bias Test Title
#'
#' Maps the selected asymmetry method to a user-facing title that names the
#' test and its broad statistical family.
#'
#' @param method The asymmetry method string.
#' @return A character string representing the test title.
#' @noRd
getAsymmetryTestTitle <- function(method) {
  switch(
    method,
    Egger = "Egger's Linear Regression Test for Funnel Plot Asymmetry",
    Begg = "Begg and Mazumdar's Rank Correlation Test for Funnel Plot Asymmetry", # nolint
    Thompson = "Thompson and Sharp's Linear Regression Test for Funnel Plot Asymmetry", # nolint
    Harbord = "Harbord's Linear Regression Test for Funnel Plot Asymmetry",
    Peters = "Peters' Linear Regression Test for Funnel Plot Asymmetry",
    Macaskill = "Macaskill's Linear Regression Test for Funnel Plot Asymmetry",
    Schwarzer = "Schwarzer's Rank Correlation Test for Funnel Plot Asymmetry",
    # Kept for future diagnostic-test-accuracy support; not exposed in metabin.
    Deeks = "Deeks' Linear Regression Test for Funnel Plot Asymmetry",
    Pustejovsky = "Pustejovsky and Rodgers' Linear Regression Test for Funnel Plot Asymmetry", # nolint
    "Test for Funnel Plot Asymmetry"
  )
}
