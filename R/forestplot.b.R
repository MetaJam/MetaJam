forestPlotClass <- R6::R6Class(
  "forestPlotClass",
  inherit = forestPlotBase,

  private = list(
    # This analysis always displays its plot, so no visibility checks are
    # needed.
    .postInit = function() {
      image <- self$results$plot
      size <- self$results$plotSizeCache$state

      # Each request creates a new image at the YAML/default size; jamovi
      # restores result state but not the dimensions. Reapply the last
      # calculated size on every request. If it is still correct, it remains in
      # use. If clearWith cleared the plot, the old size is kept until .run()
      # calculates, applies, and caches the current size. This avoids changing
      # first from the old size to the YAML/default size and then changing again
      # to the current size; the plot changes only once, directly from the old
      # size to the current size.
      if (!is.null(size)) {
        image$setSize(size$width, size$height)
      }
    },

    .run = function() {
      # Check required inputs and cached state ---------------------------------

      if (
        !hasRequiredVars(self$options, c("effectSize", "ciLower", "ciUpper"))
      ) {
        return(invisible(NULL))
      }

      image <- self$results$plot
      # Use state as a proxy for clearWith to decide whether plot preparation
      # must be recalculated. This analysis always stores non-NULL state after
      # preparing the image. clearWith removes it when plot inputs change;
      # therefore NULL state means preparation must run again. isFilled()
      # becomes FALSE for those same changes, but also when the user resizes the
      # image or changes the global theme/palette. State remains non-NULL in
      # those two rerender-only cases, so using it instead of isFilled() avoids
      # redundant data preparation and size calculation.
      if (!is.null(image$state)) {
        return(invisible(NULL))
      }

      # Prepare inputs, row types, and weights ---------------------------------

      data <- self$data
      leftVariables <- c(self$options$rowLabel, self$options$leftColumns)
      rightVariables <- self$options$rightColumns
      est <- jmvcore::toNumeric(data[[self$options$effectSize]])
      lower <- jmvcore::toNumeric(data[[self$options$ciLower]])
      upper <- jmvcore::toNumeric(data[[self$options$ciUpper]])

      # Normalize and match row types, ignoring blank or missing values.
      rowTypes <- rep("", nrow(data))
      if (!is.null(self$options$rowType)) {
        values <- trimws(tolower(data[[self$options$rowType]]))
        hasType <- !is.na(values) & nzchar(values)
        choices <- c("heading", "item", "summary")
        matches <- pmatch(values[hasType], choices, duplicates.ok = TRUE)

        if (anyNA(matches)) {
          jmvcore::reject(
            '"Row Type" values must be "heading", "item", "summary", or blank.'
          )
        }

        rowTypes[hasType] <- choices[matches]
      }

      isSummary <- rowTypes == "summary"

      # Prepare optional numeric weights for marker scaling. NULL means no
      # Weight input was selected, so the plot uses equal-size markers.
      weight <- NULL
      if (!is.null(self$options$weight)) {
        weight <- jmvcore::toNumeric(data[[self$options$weight]])

        # Summary weights are excluded from scaling and receive the maximum
        # size. Supply a positive drawing placeholder for missing summary
        # weights so users can leave those cells blank without losing the
        # diamond. Any positive value works here: forestploter excludes it
        # before normalizing study weights and then assigns the summary the
        # maximum marker size.
        weight[isSummary & is.na(weight)] <- 1
      }

      # Format left and right columns ------------------------------------------

      # Format numeric columns with shared decimal places chosen automatically
      # by .formatNumbers().
      # Keep other columns as their character labels and show missing values
      # as blanks.
      displayColumns <- lapply(
        c(leftVariables, rightVariables),
        function(variable) {
          column <- data[[variable]]
          if (is.numeric(column)) {
            private$.formatNumbers(column)
          } else {
            ifelse(is.na(column), "", as.character(column))
          }
        }
      )
      alignment <- vapply(
        c(leftVariables, rightVariables),
        function(variable) {
          private$.inferAlignment(data[[variable]])
        },
        numeric(1)
      )

      # Preserve row-label text and left alignment, regardless of storage type.
      if (!is.null(self$options$rowLabel)) {
        column <- data[[self$options$rowLabel]]
        displayColumns[[1]] <- ifelse(is.na(column), "", as.character(column))
        alignment[1] <- 0
      }

      # Format effect size and CI columns --------------------------------------

      # Format the values to the selected decimal places.
      # Show missing values as an em dash.
      # When both CI limits are missing, show only the effect size in a combined
      # column, or leave the separate CI column blank.
      # Leave the cells blank when all three values are missing.
      effectCiColumns <- list()
      effectCiHeaders <- character()
      effectCiAlignment <- numeric()

      if (self$options$effectCi) {
        digits <- as.integer(self$options$effectCiDigits)
        effectText <- private$.formatNumbers(est, digits, "\u2014")
        lowerText <- private$.formatNumbers(lower, digits, "\u2014")
        upperText <- private$.formatNumbers(upper, digits, "\u2014")
        ciMissing <- is.na(lower) & is.na(upper)
        allMissing <- is.na(est) & ciMissing
        separator <- switch(
          self$options$ciSeparator,
          comma = ", ",
          semicolon = "; ",
          enDash = "\u2013",
          to = " to "
        )
        ciText <- paste0(lowerText, separator, upperText)

        # Leave the CI blank when both limits are missing.
        # Leave the effect size blank when all three values are missing.
        ciText[ciMissing] <- ""
        effectText[allMissing] <- ""

        if (self$options$effectCiLayout == "combined") {
          brackets <- switch(
            self$options$ciBrackets,
            round = c("(", ")"),
            square = c("[", "]")
          )
          # Show only the effect size when both CI limits are missing.
          # The same ciMissing check also covers rows where all three values
          # are missing. For those rows, effectText was set to blank above,
          # so the cell stays blank.
          effectCiColumns <- list(ifelse(
            ciMissing,
            effectText,
            paste0(effectText, " ", brackets[1], ciText, brackets[2])
          ))
          effectCiHeaders <- paste0(
            self$options$effectHeader,
            " ",
            brackets[1],
            self$options$ciHeader,
            brackets[2]
          )
          # Center the effect size and CI together as one compound value.
          effectCiAlignment <- 0.5
        } else {
          # Keep the CI unbracketed when it has its own column.
          effectCiColumns <- list(effectText, ciText)
          effectCiHeaders <- c(self$options$effectHeader, self$options$ciHeader)
          # Right-align the effect size and center the CI range.
          effectCiAlignment <- c(1, 0.5)
        }
      }

      # Assemble the display table ---------------------------------------------

      leftIndices <- seq_along(leftVariables)
      rightIndices <- length(leftVariables) + seq_along(rightVariables)

      leftColumns <- displayColumns[leftIndices]
      rightColumns <- displayColumns[rightIndices]
      leftAlignment <- alignment[leftIndices]
      rightAlignment <- alignment[rightIndices]
      leftHeaders <- leftVariables
      rightHeaders <- rightVariables
      if (self$options$effectCiPosition == "left") {
        leftColumns <- c(leftColumns, effectCiColumns)
        leftHeaders <- c(leftHeaders, effectCiHeaders)
        leftAlignment <- c(leftAlignment, effectCiAlignment)
      } else {
        rightColumns <- c(effectCiColumns, rightColumns)
        rightHeaders <- c(effectCiHeaders, rightHeaders)
        rightAlignment <- c(effectCiAlignment, rightAlignment)
      }

      # Use spaces to size the CI column, following forestploter's examples.
      # The target is inspired by meta's standard 6 cm plotting area.
      # With default settings on a Windows ragg device, 48 spaces measured about
      # 5.64 cm; table padding added 0.40 cm, giving a column about 6.04 cm
      # wide. The physical width varies with the font and device.
      plotColumns <- c(
        leftColumns,
        list(rep(strrep(" ", 48), nrow(data))),
        rightColumns
      )
      plotData <- as.data.frame(plotColumns)
      names(plotData) <- c(leftHeaders, self$options$labelTop, rightHeaders)
      # Center the plotting column so the optional top label sits over the
      # middle of the forest plot area. Body cells contain only spaces; this
      # text alignment does not affect the positions of CI lines or markers.
      alignment <- c(leftAlignment, 0.5, rightAlignment)

      # Apply row styling ------------------------------------------------------

      # Prepare row styling before forestploter constructs and measures the
      # table, so bold labels and indentation contribute to its dimensions.
      #
      # Font faces follow grid::gpar(): 1 = plain, 2 = bold.
      #
      # Create a fontface matrix with the same number of rows and columns as
      # plotData. Each matrix entry controls the text in the corresponding
      # table cell. Start with plain text in every cell.
      #
      # For summary rows, set every cell in the row to bold.
      # For heading rows, set only the row-label cell to bold. When selected,
      # the row-label column is always the first column of plotData.
      # Item rows keep plain text; their labels are indented separately below.
      #
      # gridExtra needs these font faces as a vector in core$fg_params, with
      # one value for each body cell. The values must follow its cell order:
      # down the first column, then down the second column, and so on.
      #
      # gridExtra pairs each formatting value with the corresponding table
      # label, reading the labels column by column. It applies that formatting
      # when creating the cell's text grob, then arranges the grobs into a
      # matrix column by column (byrow = FALSE), matching the table layout.
      #
      # We work backwards from that layout: start with a fontface matrix
      # matching the displayed table, where row and cell styling is easy to
      # assign, then flatten it column by column with as.vector(fontface).
      # This produces the vector gridExtra needs to reconstruct the intended
      # cell formatting. Store this vector in state for measurement and drawing.
      # Source: gridExtra R/tableGrob.r, gtable_table().
      fontface <- matrix(1, nrow = nrow(plotData), ncol = ncol(plotData))
      fontface[isSummary, ] <- 2
      if (!is.null(self$options$rowLabel)) {
        fontface[rowTypes == "heading", 1] <- 2
        itemRows <- rowTypes == "item"
        plotData[[1]][itemRows] <- paste0(
          strrep(" ", 4),
          plotData[[1]][itemRows]
        )
      }

      # Prepare x-axis settings ------------------------------------------------

      # Map the UI scale ("linear" or "log") to forestploter's x_trans values
      # ("none" or "log10"). forestploter offers three log transforms ("log",
      # "log2", and "log10"); all three place points and CIs at the same
      # positions, and the base normally controls forestploter's automatic tick
      # placement. We override automatic log ticks with our own base-10 helper
      # (.computeLogTicks()) below, and keep "log10" to match its base-10 scale.
      xTrans <- if (self$options$xScale == "log") "log10" else "none"
      refLine <- if (self$options$refLineEnabled) self$options$refLine else NA

      # Validate only the axis inputs that our UI defaults or custom range/tick
      # logic directly rely on, giving clear UI errors instead of obscure
      # internal or forestploter messages (other input checks stay with
      # forestploter).
      if (self$options$xScale == "log") {
        if (self$options$refLineEnabled && self$options$refLine <= 0) {
          jmvcore::reject(
            paste(
              '"Reference line" must be greater than 0 when "Scale" is',
              '"Logarithmic" (usually 1).'
            )
          )
        }
        if (any(c(est, lower, upper) <= 0, na.rm = TRUE)) {
          jmvcore::reject(
            paste(
              '"Effect Size", "Lower Confidence Limit", and',
              '"Upper Confidence Limit" must be greater than 0 when "Scale"',
              'is "Logarithmic".'
            )
          )
        }
      }

      if (self$options$xlimCustom) {
        if (self$options$xlimLower >= self$options$xlimUpper) {
          jmvcore::reject(
            'In "Custom range", "Minimum" must be less than "Maximum".'
          )
        }
        if (self$options$xScale == "log" && self$options$xlimLower <= 0) {
          jmvcore::reject(
            paste(
              'In "Custom range", "Minimum" and "Maximum" must be greater',
              'than 0 when "Scale" is "Logarithmic".'
            )
          )
        }
      }

      # Compute the data-driven x-axis range from CIs, estimates, and the
      # reference line (when enabled; NA otherwise). forestploter's make_xlim()
      # uses lower, upper, and ref_line, while .buildPlot() also copies est
      # into lower and upper on estimate-only rows (such as regression
      # reference categories) so they draw as points without CIs. Including est
      # directly here keeps those points inside the axis range without
      # duplicating .buildPlot()'s estOnly logic (for ordinary rows, est
      # already lies between lower and upper).
      #
      # range(..., na.rm = TRUE) returns c(Inf, -Inf) when all values are
      # missing and preserves Inf/-Inf if present. Reject non-finite or
      # single-value ranges here before pretty(), .computeLogTicks(), or
      # forestploter's viewport fails on them.
      dataRange <- range(c(est, lower, upper, refLine), na.rm = TRUE)
      if (!all(is.finite(dataRange)) || dataRange[1] == dataRange[2]) {
        jmvcore::reject(
          paste(
            'Cannot determine the x-axis range: values in "Effect Size",',
            '"Lower Confidence Limit", and "Upper Confidence Limit" cannot be',
            "infinite, all missing, or all equal."
          )
        )
      }

      # Axis limits: use Custom range when enabled. Otherwise, on Linear,
      # extend xlim outward to the outer ticks of .computeLinearTicks(dataRange)
      # so both ends land on clean ticks (instead of forestploter's exact data
      # limits). On Logarithmic, keep exact data limits (matching forestploter's
      # default, passed explicitly as dataRange rather than relying implicitly
      # on NULL so ticks, validation, and forestploter stay guaranteed to
      # match): extending outward on a log scale jumps by 2.5x or 10x per step
      # and wastes plotting width.
      xlim <- if (self$options$xlimCustom) {
        c(self$options$xlimLower, self$options$xlimUpper)
      } else if (self$options$xScale == "linear") {
        range(private$.computeLinearTicks(dataRange))
      } else if (self$options$xScale == "log") {
        dataRange
      }

      # Axis ticks: target 3-6 ticks (< 7) across our ~60 mm plotting column
      # (Talbot, Lin, & Hanrahan 2010: ~1.5-2 labels/in) for comfortable
      # spacing.
      # - Custom ticks: use the user's ticks (outside ticks are dropped by
      #   forestploter rather than extending xlim).
      # - Linear: on an automatic range, reuse the ticks that xlim extended to;
      #   on a fixed Custom range, drop ticks outside xlim. See
      #   .computeLinearTicks() below.
      # - Logarithmic: replace forestploter's default log ticks (which use
      #   denser, less standard {1, 2, 3, 5, 7} steps) with 3-6 standard
      #   base-10 ticks. See .computeLogTicks() below.
      ticks <- if (self$options$ticksCustom) {
        private$.parseTicks(self$options$ticks)
      } else if (self$options$xScale == "linear") {
        if (self$options$xlimCustom) {
          private$.computeLinearTicks(xlim, clip = TRUE)
        } else {
          private$.computeLinearTicks(dataRange)
        }
      } else if (self$options$xScale == "log") {
        private$.computeLogTicks(xlim)
      }

      # Reject Custom ticks when none fall inside xlim: forestploter drops
      # outside ticks, which would leave zero ticks and fail in grid with an
      # obscure length-0 error. On a Logarithmic scale this also catches
      # all-non-positive ticks, since xlim[1] > 0.
      if (
        self$options$ticksCustom &&
          !any(ticks >= xlim[1] & ticks <= xlim[2])
      ) {
        jmvcore::reject(
          paste(
            'At least one value in "Custom ticks" must fall within the',
            "x-axis range."
          )
        )
      }

      # Map jamovi's empty string ("") to NULL so forestploter omits the bottom
      # label instead of reserving blank space below the axis.
      xlab <- if (nzchar(self$options$labelBottom)) {
        self$options$labelBottom
      } else {
        NULL
      }

      # Map empty jamovi strings ("") to NULL so forestploter omits the arrows
      # instead of drawing blank arrows for c("", ""). Arrows anchor to the
      # reference line and require a length-2 vector (left, right), so omit them
      # when the reference line is disabled and pass both sides when either is
      # set.
      arrow <- NULL
      if (
        self$options$refLineEnabled &&
          (nzchar(self$options$labelLeft) || nzchar(self$options$labelRight))
      ) {
        arrow <- c(self$options$labelLeft, self$options$labelRight)
      }

      # Prepare appearance settings --------------------------------------------

      # Leave unshaded body cells and headers transparent (NA) rather than
      # opaque white. Jamovi renders live plots onto a transparent device so
      # they dim with the UI when unselected, and supplies a white canvas
      # automatically on export. Transparent cells also avoid placing redundant
      # white rectangle shapes behind every cell in exported PowerPoint slides.
      #
      # In alternating mode, use neutral light gray ("#f2f2f2") instead of
      # forestploter's greenish-gray default ("#eff3f2"), starting on even body
      # rows so row 1 (often a heading) and the 1.5 mm header spacer stay
      # unshaded beneath the header rule. Match the fill vector length to
      # nrow(plotData) so gridExtra repeats it row-wise down each column, even
      # on single-row tables where a length-2 vector would otherwise fill across
      # columns.
      bodyFill <- if (self$options$background == "alternating") {
        rep_len(c(NA, "#f2f2f2"), nrow(plotData))
      } else {
        NA
      }

      # Use filled symbols without outline strokes: 15 = square, 16 = circle.
      # Unlike pch = 19, pch = 16 has no outline stroke, so its diameter stays
      # independent of CI line width and keeps marker area proportional to
      # Weight when a weight column is supplied.
      ciPch <- if (self$options$markerShape == "circle") 16 else 15

      # Prepare plot state and dimensions --------------------------------------

      # Store the display table and numeric inputs in image state below so
      # rendering and export can construct the plot without reloading the raw
      # dataset.
      state <- list(
        data = plotData,
        est = est,
        lower = lower,
        upper = upper,
        weight = weight,
        # Locate the plotting column after inserting generated columns.
        ci_column = length(leftColumns) + 1,
        is_summary = isSummary,
        fontface = as.vector(fontface),
        alignment = alignment,
        x_trans = xTrans,
        ref_line = refLine,
        xlim = xlim,
        ticks_at = ticks,
        xlab = xlab,
        arrow = arrow,
        body_fill = bodyFill,
        ci_pch = ciPch,
        ci_caps = self$options$ciCaps
      )

      # Measure the plot dimensions.
      oldDev <- grDevices::dev.cur()

      # Open a non-rendering ragg device to query systemfonts/textshaping
      # metrics without allocating an in-memory pixel buffer or creating
      # temporary files.
      ragg::agg_record()
      on.exit({
        grDevices::dev.off()
        if (oldDev > 1) grDevices::dev.set(oldDev)
      })

      # Print devices normally initialize the graphics-engine display list
      # with recording OFF. ragg::agg_record() starts with recording ON so
      # graphics can be captured later with recordPlot(). Here we only
      # construct and measure the plot; we do not use recordPlot().
      # Turn recording OFF so the graphics-engine display list does not
      # keep an unused record of those operations in memory.
      grDevices::dev.control(displaylist = "inhibit")

      # Construct and measure on the same device: forestploter resolves some
      # layout units during construction. Convert inches to jamovi's image units
      # (72 per inch).
      plot <- private$.buildPlot(state)
      dimensions <- forestploter::get_wh(plot, unit = "in")
      size <- list(
        width = dimensions[["width"]] * 72,
        height = dimensions[["height"]] * 72
      )

      # Apply and cache the dimensions, and save the prepared plot inputs.
      image$setSize(size$width, size$height)
      self$results$plotSizeCache$setState(size)
      image$setState(state)
    },

    .forestPlot = function(image, ...) {
      if (is.null(image$state)) {
        return(FALSE)
      }

      plot <- private$.buildPlot(image$state)
      # Grid starts its first page automatically when drawing or measuring
      # needs it. Calling .buildPlot() already starts that first page, because
      # forestploter's measurements (such as convertHeight and convertWidth)
      # query the active device. Even without those calls, grid.draw() would
      # start the first page itself, so no grid.newpage() is needed here.
      # While grid.newpage() is useful to clear an earlier plot or start
      # another page when reusing a device, we do neither here.
      # Therefore, we use grid.draw() directly. forestploter's plot() and
      # print() methods simply wrap grid.draw() with an extra grid.newpage(),
      # forcing a second page. That pushes the plot behind a blank first page
      # in PDFs and causes PowerPoint export to fail because its device
      # supports only one page.
      grid::grid.draw(plot)
      TRUE
    },

    .buildPlot = function(state) {
      # Prepare text alignment and padding -------------------------------------

      alignment <- state$alignment

      # hjust chooses which part of the text sits on the anchor:
      # 0 = left edge, 0.5 = midpoint, 1 = right edge.
      # x chooses where that anchor sits inside the cell.
      #
      # tableGrob() sizes each column from its text width plus horizontal
      # padding; it does not create a separate inner area for the text.
      # forestploter positions left-aligned text at 0.05 npc, or 5% of the cell
      # width. That inset grows with the column and can exceed the fixed
      # padding. Use half the horizontal padding at either edge instead.
      # Sources: gridExtra R/tableGrob.r, gtable_table(); grid::textGrob().
      #
      # forestploter's default cell padding is 4 mm horizontally for both body
      # and headers, with 3 mm vertically for body cells and 4 mm vertically
      # for headers. Keep the 4 mm horizontal padding and 3 mm body vertical
      # padding (1.5 mm above and below each row's text), and set header
      # vertical padding to 6 mm (3 mm above and below the header text).
      # Together with a 1.5 mm spacer row added below the header border later,
      # this gives an equal 3 mm gap above and below the header rule (6 mm total
      # between header text and body row 1, versus 3 mm between body rows).
      # Pass horizontalPadding explicitly to core and colhead, even though 4 mm
      # matches the package default, so cell padding and the half-padding text
      # inset below stay consistent if forestploter's defaults change.
      # Source: forestploter R/theme.R, core_internal and colhead_internal.
      horizontalPadding <- 4

      # Start at 0, 0.5, or 1 of the cell width. Then add the half-padding on
      # the left, leave the center unchanged, or subtract it on the right.
      # The multiplier 1 - 2 * alignment gives exactly these offsets: +1, 0, -1.
      # With 4 mm padding, x is 2 mm, 0.5 npc, or 1 npc minus 2 mm.
      # Vertical text stays centered at y = 0.5, vjust = 0.5, which shares the
      # vertical padding above and below the text without an edge inset.
      x <- grid::unit(alignment, "npc") +
        (1 - 2 * alignment) * grid::unit(horizontalPadding / 2, "mm")

      # Prepare the plot style -------------------------------------------------

      # forest_style() prepares settings; it does not construct a plot.
      # Pass the settings directly to forest() so the table is constructed
      # and measured with its final text formatting. This avoids a later
      # set_style() rebuild or edit_plot() edits to existing grobs.
      # edit_plot() changes the grobs without recalculating column widths.
      #
      # Plot elements:
      # - Use monochrome black markers, CI bars (lwd = 1.4, matching ggplot2's
      #   default error-bar weight), and summary diamonds (overriding
      #   forestploter's steel-blue "#4575b4" default). Pass both col and fill
      #   explicitly: makeci() uses col for lines/caps and fill for markers,
      #   and polygonGrob() uses col for diamond borders and fill for interiors.
      #   Note for future color options: makeci() copies rec_gp$col <- gp$fill
      #   before drawing the marker (forestploter R/makeci.R), so two-color
      #   symbols with separate outline and interior colors (pch = 21:25) would
      #   require drawing the marker in a custom fn_ci.
      # - Specify CI end cap height in absolute millimeters (1.5 mm) rather than
      #   numeric npc so caps stay the same height on every row, even if a cell
      #   in the jamovi spreadsheet contains a line break (e.g., pasted from
      #   Excel) and makes that row taller.
      # - Soften the dashed reference line from forestploter's default
      #   col = "grey20", lwd = 1 to col = "grey45", lwd = 0.8 so it sits
      #   behind the black CI bars.
      # - Center the bottom x-axis label under the axis midpoint instead of
      #   forestploter's default "refline" alignment, which shifts the label
      #   off-center when the reference line is not near the middle of the
      #   range.
      # - Use fit = "width" (not "both"): initial dimensions still come from
      #   get_wh() using our natural 48-space (~6 cm) CI column, while dragging
      #   the plot wider or narrower in jamovi resizes only the CI plotting
      #   area. Keeping vertical height unstretched avoids accidentally adding
      #   blank space between fixed-font rows when a user drags the resize
      #   corner.
      #
      # Table styling:
      # forest_style() accepts gridExtra table settings through ...:
      # core controls body cells; colhead controls column headings.
      # Each part can specify fg_params (text), bg_params (background),
      # padding, and the drawing functions fg_fun and bg_fun.
      # forestploter merges these settings into the theme used by tableGrob().
      #
      # With the default drawing functions, fg_params are passed to
      # gridExtra:::text_grob() and bg_params to gridExtra:::rect_grob().
      # Inspect formals() on those helpers for accepted parameter names.
      #
      # Pass state$body_fill to both fill and col in core$bg_params so each
      # shaded cell's border matches its fill and adjacent cells merge without
      # hairline seams.
      #
      # Headers follow their column's alignment. For body cells, rep() with
      # each = nrow(state$data) repeats each value down its column before
      # moving to the next. This follows gridExtra's column-wise cell order,
      # as with the fontface matrix above.
      # Source: gridExtra R/tableGrob.r, gtable_table().
      #
      # gridExtra collects fg_params in a data frame before drawing the cells.
      # Simple mm or npc units have numeric storage. Our npc + mm positions
      # have list storage so they can retain both parts of the calculation.
      #
      # Neither form has its own as.data.frame() method. R's default method
      # accepts the numeric storage of simple units but rejects our
      # list-based x.
      # I() adds the AsIs class, whose method stores x as one list column.
      # Each entry contains the x position for one table cell, including its
      # npc and mm components, ready to pass to the cell's text grob.
      # Sources: gridExtra gtable_table(); base as.data.frame.default()
      # and as.data.frame.AsIs().
      style <- forestploter::forest_style(
        ci = grid::gpar(col = "black", fill = "black", lwd = 1.4),
        ci_pch = state$ci_pch,
        ci_t_height = if (state$ci_caps) grid::unit(1.5, "mm") else NULL,
        summary = grid::gpar(col = "black", fill = "black"),
        ref_line = grid::gpar(col = "grey45", lty = "dashed", lwd = 0.8),
        xlab_adjust = "center",
        fit = "width",
        core = list(
          fg_params = list(
            fontface = state$fontface,
            hjust = rep(alignment, each = nrow(state$data)),
            x = I(rep(x, each = nrow(state$data)))
          ),
          bg_params = list(fill = state$body_fill, col = state$body_fill),
          padding = grid::unit(c(horizontalPadding, 3), "mm")
        ),
        colhead = list(
          fg_params = list(
            hjust = alignment,
            x = I(x)
          ),
          bg_params = list(fill = NA, col = NA),
          padding = grid::unit(c(horizontalPadding, 6), "mm")
        )
      )

      # Build the plot ---------------------------------------------------------

      # Allow effect sizes without CI limits to appear as points.
      # This lets users plot reference values such as 0 or 1 without
      # supplying a CI.
      # forestploter needs both CI limits to draw the point.
      # Set both to the effect size so the CI line has no length.
      # Change only the drawing values and leave the original values unchanged.
      # Skip summary rows because their diamonds need a CI.
      lower <- state$lower
      upper <- state$upper
      estOnly <- !state$is_summary &
        !is.na(state$est) &
        is.na(lower) &
        is.na(upper)
      lower[estOnly] <- state$est[estOnly]
      upper[estOnly] <- state$est[estOnly]

      # Suppress CI end caps on reference-only rows, where lower and upper were
      # both set to the estimate above. forest_style(ci_t_height = ...) accepts
      # only one value for the whole plot, so wrap makeci() in a per-row fn_ci
      # callback that clears t_height whenever lower == upper (which also skips
      # end caps on any zero-width interval). forest() requires fn_ci to accept
      # these 9 argument names and calls it once per non-summary row.
      drawCi <- function(
        est,
        lower,
        upper,
        sizes,
        xlim,
        pch,
        gp,
        t_height,
        nudge_y
      ) {
        if (isTRUE(lower == upper)) {
          t_height <- NULL
        }
        forestploter::makeci(
          est = est,
          lower = lower,
          upper = upper,
          pch = pch,
          sizes = sizes,
          gp = gp,
          t_height = t_height,
          xlim = xlim,
          nudge_y = nudge_y
        )
      }

      # Use 0.8 for equal-size markers and as the maximum when weights are
      # supplied. This is within forestploter's documented useful range of
      # about 0.2 to 1.5, giving more prominent squares and circles than its
      # default of 0.4 while leaving room above and below the summary diamonds.
      plot <- forestploter::forest(
        data = state$data,
        est = state$est,
        lower = lower,
        upper = upper,
        sizes = if (is.null(state$weight)) 0.8 else state$weight,
        ref_line = state$ref_line,
        ci_column = state$ci_column,
        is_summary = state$is_summary,
        fn_ci = drawCi,
        style = style
      )

      # Work around forestploter's automatic ticks_digits bug
      # (adayim/forestploter#91), which over-rounds wide log10 axes (e.g.
      # 0.01-100 -> 0, 0, 1, 10, 100) and narrow linear axes (e.g. 0.2-0.3 ->
      # 0.2, 0.2, 0.2, 0.3, 0.3, 0.3). Integer 6L tells forestploter to drop
      # trailing zeros while keeping up to 6 decimal places (avoiding
      # floating-point noise on large log10 ticks).
      # Once #91 is fixed upstream, remove ticks_digits = 6L.
      plot <- forestploter::set_xaxis(
        plot,
        xlim = state$xlim,
        ticks_at = state$ticks_at,
        ticks_digits = 6L,
        x_trans = state$x_trans
      )

      if (!is.null(state$xlab) || !is.null(state$arrow)) {
        plot <- forestploter::set_labs(
          plot,
          xlab = state$xlab,
          arrow = state$arrow
        )
      }

      # Read the supplied values as weights, rather than raw marker sizes.
      # "proportional" scaling follows meta's largest-weight normalization:
      # the largest study gets size 0.8, and square roots of relative weights
      # determine the smaller marker dimensions. Equal study weights therefore
      # give equal sizes of 0.8, matching the default without a Weight input.
      # Unlike "range" scaling, this does not stretch nearly equal weights to
      # opposite ends of the size range. Because R's pointsGrob() scales both
      # width and height linearly by size, taking square roots makes marker area
      # proportional to weight for both squares and circles.
      #
      # Missing summary weights have a drawing placeholder from preparation;
      # otherwise keep forestploter's handling of missing and summary weights.
      # Its "proportional" method also has a visibility floor of 0.35 times
      # the maximum of 0.8, so very small study markers stop at 0.28.
      # Keep the package's default lower range value of 0.2; "proportional"
      # uses only the upper value for sizing and applies its built-in floor.
      # scale_sizes() rebuilds the plot, but the package reuses its cached
      # table when the display data and table theme have not changed. Accept
      # the rebuild to use this public helper rather than maintaining our own
      # scaling logic solely to avoid it.
      # Sources: forestploter R/scale_sizes.R, R/helper.R, R/draw_forest.R
      # and R/forest.R, cached_table().
      if (!is.null(state$weight)) {
        plot <- forestploter::scale_sizes(
          plot,
          method = "proportional",
          range = c(0.2, 0.8)
        )
      }

      # Add a single rule below the column headers (lwd = 0.8 instead of
      # add_border()'s default 2.0) and an empty 1.5 mm spacer row beneath it.
      # Combined with body row 1's 1.5 mm top half-padding, this gives an equal
      # 3 mm gap above and below the rule. Inserting an empty spacer row rather
      # than enlarging row 1 keeps row 1's text and CI marker centered together
      # (makeci() always places markers at y = 0.5 npc) and keeps every body
      # row the same height.
      #
      # Apply these direct gtable edits last: set_xaxis(), set_labs(), and
      # scale_sizes() rebuild the plot from its recipe and reject edited plots.
      plot <- forestploter::add_border(
        plot,
        part = "header",
        where = "bottom",
        gp = grid::gpar(lwd = 0.8)
      )

      headerRow <- max(plot$layout$b[plot$layout$name == "colhead-fg"])
      plot <- gtable::gtable_add_rows(
        plot,
        heights = grid::unit(1.5, "mm"),
        pos = headerRow
      )

      # Extend the reference line up to meet the header rule, matching meta and
      # metafor. Inserting the spacer row shifts body row 1 and the reference
      # line down by one grid row, leaving a 1.5 mm gap below the rule; setting
      # the reference line's top row (t) back to headerRow + 1 pulls it up
      # through the spacer row. When the reference line is disabled, isRefLine
      # is all FALSE and the assignment leaves the layout unchanged.
      isRefLine <- startsWith(plot$layout$name, "ref.line-")
      plot$layout$t[isRefLine] <- headerRow + 1

      plot
    },

    # Format numeric values as fixed-decimal strings using digits when supplied.
    # When digits is omitted, infer shared decimal places for consistent column
    # formatting, since numeric inputs do not retain trailing zeros. Try zero
    # through four places; if none fits, use two places for the whole column.
    # Generated effect-size/CI columns supply digits directly.
    # Missing values use the supplied replacement string (blank by default).
    .formatNumbers = function(column, digits = NULL, missingText = "") {
      if (is.null(digits)) {
        # The loop below compares each value with its rounded value using
        # abs(values - round(values, candidate)). Missing values propagate
        # through this calculation, and Inf - Inf produces NaN. Exclude both
        # so the comparison cannot make the loop's if condition missing.
        values <- column[is.finite(column)]

        # Zero through four places covers typical hand-entered values, from
        # integer counts to four-decimal rates or p-values. More than four
        # places suggests unrounded or computed values, which fall back to a
        # conventional two-decimal table format. The 1e-8 tolerance (around
        # sqrt(.Machine$double.eps)) ignores binary floating-point noise when
        # choosing digits, while formatC below formats the original values.
        maxDigits <- 4
        tolerance <- 1e-8
        digits <- 2
        for (candidate in 0:maxDigits) {
          if (all(abs(values - round(values, candidate)) < tolerance)) {
            digits <- candidate
            break
          }
        }
      }

      text <- formatC(column, format = "f", digits = digits)
      # Check the original numbers: formatted NA and NaN are character labels,
      # so checking the strings would no longer identify these missing values.
      text[is.na(column)] <- missingText
      text
    },

    # Infer horizontal alignment for a display column:
    #   0   = left   (text or empty text columns)
    #   0.5 = center (numeric combinations: ranges, counts with percentages)
    #   1   = right  (single numbers, percentages, or p-values)
    # Numeric columns align right directly; other columns are checked by text.
    .inferAlignment = function(column) {
      if (is.numeric(column)) {
        return(1)
      }

      # Use as.character() to check factor columns by their text labels.
      # Replace nonbreaking and thin spaces with ordinary spaces: pasted values
      # such as "1 234" and "25 %" may contain these lookalike characters.
      # This also lets trimws() remove cells containing only those spaces.
      # Only this copy is changed; the displayed text keeps its original spaces.
      values <- chartr("\u00a0\u202f\u2009", "   ", as.character(column))
      values <- trimws(values)
      # Ignore missing and blank cells when counting matches. If none remain,
      # use left alignment.
      values <- values[!is.na(values) & nzchar(values)]
      if (length(values) == 0) {
        return(0)
      }

      # Use a regular string instead of a raw string r"(...)" so R expands
      # \uXXXX escapes (raw strings leave \uXXXX literal and would require
      # literal Unicode, which triggers R CMD check's non-ASCII warning).
      # (?x:...) allows indentation and comments; spaces inside [...] still
      # match spaces. Non-capturing groups (?:...) keep alternatives together
      # without saving matched text. Use perl = TRUE for this syntax.
      # Leave ^ and $ out of the number pattern so we can reuse it inside
      # ranges and other combinations. Add them when matching a whole cell.
      number <- "(?x:
        # Optional comparison, with or without p/P: <0.01 or P = 0.05
        (?:(?:[pP]\\s*)?[<>=\u2264\u2265]{1,2}\\s*)?

        # Optional plus or minus sign: +, -, or Unicode minus
        [+\u2212-]?

        (?:
          # Digits before the decimal point: 1234 or 1,234
          (?:[0-9]{1,3}(?:[, '\u2019][0-9]{3})+|[0-9]+)
          # Optional decimal part: 1234.56 or 1,234.56
          (?:\\.[0-9]*)?
          |
          # Or a decimal without a leading zero: .25
          \\.[0-9]+
        )

        # Optional exponent: 1.2e-3
        (?:[eE][+\u2212-]?[0-9]+)?

        # Optional percent sign
        \\s*%?
      )"
      # Match the whole cell, allowing up to three trailing significance stars.
      isNumber <- grepl(
        paste0("^", number, "\\s*\\*{0,3}$"),
        values,
        perl = TRUE
      )

      # Require more than half the nonblank cells to match. This allows
      # occasional annotations such as "Reference" or "Not estimable" without
      # changing the column's alignment. If neither category exceeds 50%,
      # keep left alignment.
      if (mean(isNumber) > 0.5) {
        return(1)
      }

      # A pair is two numbers separated by punctuation, a symbol, or "to".
      # Examples include ranges, events/totals, mean +/- SD, and statistics
      # followed by p-values:
      #   "0.80, 1.25", "1.2 to 3.4", "15/120", "12 +/- 3"
      #   "152, P < 0.001", "23.1, p = 0.006"
      pair <- paste0(
        number,
        "\\s*(?:,|;|to|/|\u00b1|\\+/-|\u2013|\u2212|-)\\s*",
        number
      )

      # A pair enclosed in matching round or square brackets.
      # Examples: "(0.80, 1.25)" or "[0.80, 1.25]".
      # fmt: skip
      bracketedPair <- paste0(
        "(?:\\[\\s*", pair, "\\s*\\]|",
        "\\(\\s*", pair, "\\s*\\))"
      )

      # A number enclosed in matching round or square brackets.
      # Examples: "(15.3%)" or "[0.05]".
      # fmt: skip
      bracketedNumber <- paste0(
        "(?:\\(\\s*", number, "\\s*\\)|",
        "\\[\\s*", number, "\\s*\\])"
      )

      # Match numeric combinations that read best when centered.
      # fmt: skip
      compound <- paste0(
        "^(?:",
        # A pair on its own.
        pair, "|",

        # A bracketed number or pair, alone or after a number or pair:
        # "(15.3%)", "[0.80, 1.25]", "1.05 [0.80, 1.25]",
        # "42 (15.3%)", "15/120 (12.5%)", "15/120 [0.08, 0.20]".
        "(?:(?:", pair, "|", number, ")\\s*)?",
        "(?:", bracketedPair, "|", bracketedNumber, ")",

        # Allow up to three significance stars after the complete value.
        ")\\s*\\*{0,3}$"
      )

      # Without a space after the comma, "1,234" matches both a grouped number
      # and a pair. Count it only as a single number. With a space, "1, 234"
      # does not match thousands grouping and counts as a pair.
      isCompound <- !isNumber & grepl(compound, values, perl = TRUE)
      if (mean(isCompound) > 0.5) {
        return(0.5)
      }
      0
    },

    # Parse a comma-separated string of tick positions into finite numbers.
    # Non-numeric and non-finite tokens are silently dropped.
    .parseTicks = function(text) {
      tokens <- trimws(strsplit(text, ",", fixed = TRUE)[[1]])
      values <- suppressWarnings(as.numeric(tokens))
      # Use is.finite() rather than !is.na(): as.numeric() also parses text
      # such as "Inf", "Infinity", or overflows (e.g. "1e999") into Inf/-Inf,
      # so is.finite() drops NA, NaN, and +/-Inf in one check.
      values <- values[is.finite(values)]

      if (length(values) == 0) {
        jmvcore::reject(
          paste(
            "Please enter one or more comma-separated numbers for",
            '"Custom ticks" (e.g. 0.5, 1, 2).'
          )
        )
      }

      values
    },

    # Compute automatic tick positions for a linear range.
    #
    # Targets 3-6 ticks (< 7) on our ~60 mm plotting column, matching
    # .computeLogTicks().
    #
    # base::pretty() always picks evenly spaced round ticks that cover
    # axisRange from the outside, so its first and last ticks sit at or beyond
    # the ends of axisRange (e.g., for [-0.4, 0.76], pretty() returns
    # -0.5, 0, 0.5, 1). Both modes start at n = 4 (matching metafor's
    # steps = 5), then adjust by one step in opposite directions depending on
    # whether those outer ticks are kept or dropped:
    # - clip = FALSE (automatic linear range): keep the outer ticks so the
    #   caller can extend xlim outward to range(ticks) (e.g., [-0.5, 1]) and
    #   land ticks at both axis ends. Keeping outer ticks pushes counts upward
    #   (plain n = 4 exceeds 6 ticks on ~32% of ranges), so retry n = 3 when
    #   more than 6 ticks result (keeping ~99% of ranges within 3-6 ticks).
    # - clip = TRUE (fixed range: Custom range on Linear, or Step 3 fallback in
    #   .computeLogTicks()): drop ticks outside axisRange because the axis ends
    #   are fixed (e.g., for [-0.4, 0.76], -0.5 and 1 are dropped). Dropping
    #   outer ticks pushes counts downward (plain n = 4 drops to 2 ticks on ~5%
    #   of ranges), so retry default n = 5 when fewer than 3 ticks remain
    #   (keeping ~99% of ranges within 3-6 ticks, without pure n = 5's
    #   crowding).
    .computeLinearTicks = function(axisRange, clip = FALSE) {
      minTicks <- 3
      maxTicks <- 6

      ticks <- pretty(axisRange, n = 4)
      if (!clip) {
        if (length(ticks) > maxTicks) {
          ticks <- pretty(axisRange, n = 3)
        }
        return(ticks)
      }

      # Use a relative tolerance scaled to the axis span: unlike
      # .formatNumbers(), which checks fixed decimal places (down to 0.0001)
      # using an absolute 1e-8 tolerance, an axis can span tiny or huge numbers
      # where rounding error grows with the size of the numbers, so no fixed
      # tolerance works at every scale. The 1e-12 factor is inspired by base R's
      # axis-tick fuzz in R src/main/plot.c (CreateAtVector()).
      tolerance <- 1e-12 * diff(axisRange)
      ticks <- private$.clipTicks(ticks, axisRange, tolerance)
      if (length(ticks) < minTicks) {
        ticks <- private$.clipTicks(
          pretty(axisRange, n = 5),
          axisRange,
          tolerance
        )
      }
      ticks
    },

    # Compute automatic tick positions for a positive logarithmic range.
    #
    # Modeled on base R's grDevices::axisTicks(..., log = TRUE) (GLPretty() in
    # R src/main/graphics.c and CreateAtVector() in src/main/plot.c) and the
    # standard 1-2-5 decade series (Cox 2018, 2022, The Stata Journal). Tries
    # three steps from cleanest log spacing to finest (powers of 10 -> 1-2-5 ->
    # linear pretty()) and stops at the first step with at least 3 ticks,
    # keeping a 3-6 tick target (< 7) on our ~60 mm plotting column
    # (Talbot, Lin, & Hanrahan 2010, IEEE TVCG: ~1.5-2 labels/in):
    # - Minimum 3 ticks: 1 tick gives no scale and 2 ticks barely anchor an
    #   axis, whereas 3 ticks (left, middle, right) make the scale readable.
    # - Maximum 6 ticks: matches .computeLinearTicks() and keeps comfortable
    #   breathing room between labels on 60 mm.
    .computeLogTicks = function(axisRange) {
      minTicks <- 3
      maxTicks <- 6

      # Scale tolerance to each endpoint separately (matching base R's log-axis
      # fuzz in R src/main/plot.c, CreateAtVector()): on a wide log axis the
      # upper end can be millions of times larger than the lower end, so one
      # span-based tolerance would be far too large at the small lower end.
      tolerance <- 1e-12 * axisRange

      logRange <- log10(axisRange)
      powers <- 10^seq(floor(logRange[1]), ceiling(logRange[2]))

      # Step 1: Powers of 10 (1 x 10^k).
      # Equal log spacing. When more than 6 fit, keep evenly spaced powers of
      # 10 (anchored at 10^0 = 1 when in range, or the first tick otherwise).
      ticks <- private$.clipTicks(powers, axisRange, tolerance)
      if (length(ticks) >= minTicks) {
        if (length(ticks) > maxTicks) {
          # Step every 2nd, 3rd, ... decade so at most maxTicks remain
          # (e.g., 7-11 ticks -> stride = 2; 12-16 -> stride = 3).
          stride <- ceiling((length(ticks) - 1) / (maxTicks - 1))
          # Recover integer exponents (round() clears any tiny offset from
          # endpoint clamping) so we can pick ticks every stride steps from
          # anchor.
          exponents <- round(log10(ticks))
          anchor <- if (0 %in% exponents) 0 else exponents[1]
          ticks <- ticks[(exponents - anchor) %% stride == 0]
        }
        return(ticks)
      }

      # Step 2: Subdivide each decade with 1-2-5 (1, 2, 5 x 10^k).
      # 1, 2, and 5 are the only positive integers below 10 that divide 10
      # evenly, giving exact 1-digit decimal reciprocals (0.5, 0.2) that mirror
      # symmetrically around 1 and split each decade into nearly equal
      # log-space chunks (~30% / 40% / 30%). If a 2-to-3-decade range misses
      # outer powers of 10 so Step 1 found only 2 ticks and 1-2-5 exceeds 6
      # ticks (e.g., [0.02, 9.9] -> 8 ticks), fall back to 1, 3 x 10^k
      # (matching scales::breaks_log()): 3 is the closest integer to the
      # geometric midpoint sqrt(10) (~3.16), giving nearly equal log spacing
      # (~48% / 52%) instead of 1, 5's lopsided ~70% / 30% split, and always
      # yields 4 or 5 ticks.
      ticks <- private$.clipTicks(
        as.vector(outer(c(1, 2, 5), powers)),
        axisRange,
        tolerance
      )
      if (length(ticks) >= minTicks) {
        if (length(ticks) > maxTicks) {
          ticks <- private$.clipTicks(
            as.vector(outer(c(1, 3), powers)),
            axisRange,
            tolerance
          )
        }
        return(ticks)
      }

      # Step 3: Linear fallback for narrower ranges (< 1 decade, e.g.,
      # [0.8, 1.25]), where fewer than 3 of Step 2's 1-2-5 ticks fit.
      private$.computeLinearTicks(axisRange, clip = TRUE)
    },

    # Clip candidate ticks to axisRange, clamping near-endpoint rounding error.
    #
    # tolerance may be a single number applied to both ends (used on linear
    # axes) or a length-2 vector giving separate lower and upper tolerances
    # (used on logarithmic axes).
    .clipTicks = function(ticks, axisRange, tolerance) {
      tolerance <- rep_len(tolerance, 2)

      # Replace ticks that land extremely close to an endpoint due to binary
      # floating-point rounding (e.g., pretty(c(0.3, 0.7), n = 4) giving
      # 0.7000000000000001, or exp(log(0.1)) giving 0.10000000000000002) with
      # the exact endpoint so neither the range filter below nor forestploter's
      # own xlim filter drops them.
      ticks[abs(ticks - axisRange[1]) <= tolerance[1]] <- axisRange[1]
      ticks[abs(ticks - axisRange[2]) <= tolerance[2]] <- axisRange[2]

      # Drop ticks outside axisRange.
      ticks[ticks >= axisRange[1] & ticks <= axisRange[2]]
    }
  )
)
