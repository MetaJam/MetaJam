#' Evaluate an Analysis Block with Notice Handling
#'
#' Called from `.run()` to evaluate `expr` while collecting general notices,
#' then insert general and result-specific notices into `self$results`.
#'
#' Errors are not caught and propagate normally to jamovi without inserting
#' notices. Avoid `return()` inside `expr`, which exits the caller immediately
#' and skips notice display.
#'
#' @param self The jamovi `self` object.
#' @param expr The `.run()` body expression to evaluate.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
withNotices <- function(self, expr) {
  # 1. Evaluate expr and collect general notices
  collected <- collectNotices(expr)

  # 2. Insert general and result-specific notices into self$results
  displayNotices(self$results, collected$notices)

  invisible(NULL)
}


#' Evaluate a Model Expression and Cache It with Its Notices
#'
#' Calls `collectNotices()` for cached model computations (such as `meta::*`,
#' `meta::metareg()`, `meta::metainf()`, `meta::metacum()`, and
#' `meta::trimfill()`) and stores the returned `list(value, notices)` envelope
#' directly in `element$state`. Storing an envelope rather than attaching an
#' attribute to the model allows `NULL` model results (e.g., `meta::trimfill()`
#' with `k <= 2` or `meta::metainf()` / `meta::metacum()` with `k < 2`) to be
#' cached together with their warnings.
#'
#' Evaluate `self$model` before calling `cacheModel()` for any model that
#' depends on it, so main-model notices are not captured under that model.
#'
#' @param element A jamovi result element whose `$state` caches the model
#'   (e.g., `self$results$text`, `group$subgroupText`,
#'   `self$results$trimFillText`).
#' @param expr The expression to evaluate (model call plus any model cleanup).
#' @return The evaluated value of `expr` (`collected$value`).
#' @noRd
cacheModel <- function(element, expr) {
  collected <- collectNotices(expr)
  element$setState(collected)
  collected$value
}


#' Cache Notices Without a Model Object
#'
#' Stores notices from results that do not cache a model (such as
#' `asymmetryTestText` and `lfkIndexText`) in the same `list(value, notices)`
#' envelope used by `cacheModel()`, so `displayNotices()` reads every cached
#' slot uniformly via `$state$notices`. Stores `NULL` when no notices were
#' collected so jamovi serializes zero state bytes.
#'
#' @param element A jamovi result element whose `$state` caches the notices.
#' @param notices A `list(warnings, messages)` from `collectNotices()`, or
#'   `NULL`.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
cacheNotices <- function(element, notices) {
  state <- if (!is.null(notices)) {
    list(value = NULL, notices = notices)
  }
  element$setState(state)
  invisible(NULL)
}


#' Evaluate an Expression While Collecting Warnings and Messages
#'
#' Shared helper used by `withNotices()`, `cacheModel()`, and results that
#' cache notices via `cacheNotices()` (such as `populateAsymmetryTestText()`
#' and `populateLfkIndexText()`).
#'
#' Warnings are collected as `WARNING` notices and messages as `INFO` notices.
#' Collected conditions are muffled so they do not propagate to enclosing
#' handlers. Known noise patterns (Rtools builder path warnings,
#' `packageStartupMessage`, and blank/whitespace-only strings) are filtered out.
#'
#' Stores only deduplicated plain character vectors—never raw condition objects,
#' whose `$call` could capture an R6 enclosing environment during jamovi's
#' `saveRDS()` state serialization. Avoid `return()` inside `expr`, which exits
#' the caller immediately and skips returning the collected notices.
#'
#' @param expr The expression to evaluate.
#' @return A list with `value` (the evaluated result of `expr`) and `notices`
#'   (a list with `warnings` and `messages` character vectors, or `NULL` when
#'   no warnings or messages were collected).
#' @noRd
collectNotices <- function(expr) {
  warnings <- character()
  messages <- character()

  # 1. Intercept and muffle warnings and messages while letting errors propagate
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      msg <- trimws(conditionMessage(w))
      if (nzchar(msg) && !grepl("C:/Rtools/home/builder", msg, fixed = TRUE)) {
        warnings <<- c(warnings, msg)
      }
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      # Package startup output is dependency-loading noise,
      # not analysis feedback.
      if (!inherits(m, "packageStartupMessage")) {
        msg <- trimws(conditionMessage(m))
        if (nzchar(msg)) {
          messages <<- c(messages, msg)
        }
      }
      invokeRestart("muffleMessage")
    }
  )

  # 2. Remove duplicate warnings and messages
  warnings <- unique(warnings)
  messages <- unique(messages)

  notices <- if (length(warnings) > 0 || length(messages) > 0) {
    list(warnings = warnings, messages = messages)
  }

  list(value = value, notices = notices)
}


#' Display General and Result-Specific Notices
#'
#' Places general notices at the top of `results`, and result-specific notices
#' directly above the results they apply to. Reading result-specific notices
#' from `$state$notices` ensures they still appear whenever a cached result is
#' reused without recomputing.
#'
#' Placement:
#' - Top of `results`: general notices (e.g., `omitEmptyRows()`, method
#'   warnings, or any other notice not tied to a specific result) plus
#'   main-model notices when at least one result depending on `self$model` is
#'   visible.
#' - Each visible subgroup (`Group` in `subgroupModels`): subgroup model
#'   notices, at the top of its `Group`.
#' - Each visible meta-regression model (`Group` in `metaRegModels`):
#'   regression model notices, at the top of its `Group`.
#' - Each visible standalone result (leave-one-out, cumulative, asymmetry test,
#'   trim-and-fill, LFK index): directly before it in `results`.
#'
#' @param results The jamovi `self$results` (`Group`) object.
#' @param generalNotices A `list(warnings, messages)` of general notices
#'   collected during `.run()`, or `NULL`.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
displayNotices <- function(results, generalNotices = NULL) {
  # 1. General and main-model notices: at the top of results.
  #    General notices always display (they apply to all sections, including
  #    subgroups). Main-model notices apply to every section except subgroups
  #    (which fit independent models), so show them only when at least one
  #    self$model-dependent result is visible—avoiding stale main-model warnings
  #    when only subgroups are shown.
  #
  #    For `metaRegModels`, we check each block's `visible` and `$state`:
  #    - `Array$visible` does not inspect child items and stays TRUE when no
  #      `visible:` rule is set in .r.yaml, so we must check each child `group`.
  #    - Non-NULL `$state` skips empty regression blocks (blocks with no terms).
  #      Unlike other sections, which always use `self$model` when visible, an
  #      empty regression block stays visible as a placeholder without fitting
  #      a model.
  showMainNotices <-
    results$text$visible ||
    results$plot$visible ||
    any(vapply(
      results$metaRegModels$items,
      function(group) group$visible && !is.null(group$metaRegText$state),
      logical(1)
    )) ||
    results$leaveOneOutText$visible ||
    results$leaveOneOutPlot$visible ||
    results$cumulativeText$visible ||
    results$cumulativePlot$visible ||
    results$funnelPlot$visible ||
    results$asymmetryTestText$visible ||
    results$asymmetryPlot$visible ||
    results$trimFillText$visible ||
    results$trimFillFunnelPlot$visible ||
    results$doiPlot$visible ||
    results$lfkIndexText$visible

  mainNotices <- if (showMainNotices) results$text$state$notices
  topNotices <- list(
    warnings = c(generalNotices$warnings, mainNotices$warnings),
    messages = c(generalNotices$messages, mainNotices$messages)
  )
  insertNotices(results, topNotices)

  # 2. Subgroup notices: at the top of each visible subgroupModels Group
  for (group in results$subgroupModels$items) {
    if (!group$visible) {
      next
    }

    insertNotices(group, group$subgroupText$state$notices)
  }

  # 3. Meta-regression notices: at the top of each visible metaRegModels Group
  for (group in results$metaRegModels$items) {
    if (!group$visible) {
      next
    }

    insertNotices(group, group$metaRegText$state$notices)
  }

  # 4. Standalone result notices: directly before each visible result in results
  if (results$leaveOneOutText$visible || results$leaveOneOutPlot$visible) {
    insertNotices(
      results,
      results$leaveOneOutText$state$notices,
      before = "leaveOneOutText"
    )
  }

  if (results$cumulativeText$visible || results$cumulativePlot$visible) {
    insertNotices(
      results,
      results$cumulativeText$state$notices,
      before = "cumulativeText"
    )
  }

  if (results$asymmetryTestText$visible) {
    insertNotices(
      results,
      results$asymmetryTestText$state$notices,
      before = "asymmetryTestText"
    )
  }

  if (results$trimFillText$visible || results$trimFillFunnelPlot$visible) {
    insertNotices(
      results,
      results$trimFillText$state$notices,
      before = "trimFillText"
    )
  }

  if (results$lfkIndexText$visible) {
    insertNotices(
      results,
      results$lfkIndexText$state$notices,
      before = "lfkIndexText"
    )
  }

  invisible(NULL)
}


#' Insert Warning and Info Notice Elements into a Jamovi Result Container
#'
#' Inserts `WARNING` and `INFO` notices into `container`, placing warnings above
#' info notices. When `before` is supplied, the insertion index is resolved
#' dynamically from `container$itemNames` so earlier insertions do not shift
#' subsequent placements. Notice element names are derived from `before` (or
#' `"notice"` when inserting at the top of `container`), producing
#' `<prefix>Warning` and `<prefix>Info`.
#'
#' @param container A jamovi `Group` (such as `self$results` or an item `Group`
#'   inside `subgroupModels` / `metaRegModels`).
#' @param notices A list with `warnings` and `messages` character vectors, or
#'   `NULL`.
#' @param before Optional name of an existing child in `container` to insert
#'   immediately before. When `NULL`, inserts at position `1`.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
insertNotices <- function(container, notices, before = NULL) {
  # 1. Deduplicate merged notice sources (generalNotices + mainNotices)
  warnings <- unique(notices$warnings)
  messages <- unique(notices$messages)

  if (length(warnings) == 0 && length(messages) == 0) {
    return(invisible(NULL))
  }

  # 2. Resolve insertion index and unique notice name prefix within container
  index <- if (is.null(before)) {
    1
  } else {
    match(before, container$itemNames, nomatch = 1)
  }
  prefix <- if (is.null(before)) "notice" else before

  # 3. Insert INFO first, then WARNING at the same index so WARNING sits above
  #    INFO. Every jmvcore Group exposes self$options via container$options.
  #    Always call setContent() rather than Notice$new(content = ...) so
  #    jmvcore marks the notice as non-stale (private$.stale <- FALSE).
  if (length(messages) > 0) {
    infoNotice <- jmvcore::Notice$new(
      options = container$options,
      name = paste0(prefix, "Info"),
      type = jmvcore::NoticeType$INFO
    )
    infoNotice$setContent(paste(messages, collapse = "\n\n"))
    container$insert(index, infoNotice)
  }

  if (length(warnings) > 0) {
    warningNotice <- jmvcore::Notice$new(
      options = container$options,
      name = paste0(prefix, "Warning"),
      type = jmvcore::NoticeType$WARNING
    )
    warningNotice$setContent(paste(warnings, collapse = "\n\n"))
    container$insert(index, warningNotice)
  }

  invisible(NULL)
}
