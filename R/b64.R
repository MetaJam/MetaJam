# buildB64Map ---------------------------------------------------------------

#' Build a B64-to-original-name mapping
#'
#' Returns a named character vector where names are B64-encoded strings and
#' values are the original human-readable names.
#'
#' @param origNames Character vector of original variable names
#' @return Named character vector: `c(b64name = "Original Name", ...)`
#' @noRd
buildB64Map <- function(origNames) {
  stats::setNames(origNames, jmvcore::toB64(origNames))
}


# decodeB64 -----------------------------------------------------------------

#' Replace B64 tokens in text with original variable names
#'
#' Scans a character vector for B64-encoded tokens and substitutes the
#' original names. Replacements are applied **longest B64 key first** to
#' prevent partial-match corruption (e.g. B64 for "cat" is a prefix of
#' B64 for "cats").
#'
#' @param text Character vector of strings to decode
#' @param b64Map Named character vector from `buildB64Map()`
#' @return Character vector with B64 tokens replaced
#' @noRd
decodeB64 <- function(text, b64Map) {
  if (length(text) == 0) {
    return(text)
  }

  # Sort by key length descending — longest first
  ord <- order(nchar(names(b64Map)), decreasing = TRUE)

  for (i in ord) {
    text <- gsub(names(b64Map)[i], b64Map[i], text, fixed = TRUE)
  }

  text
}


# decodeB64Conditions -------------------------------------------------------

#' Decode B64 tokens in warnings, messages, and errors
#'
#' Warnings and messages are re-signaled after decoding so the notice handlers
#' in `notices.R` can keep handling them in one place. Package startup messages
#' are left untouched so `collectNotices()` still filters them out. The original
#' B64 condition is muffled. Errors are decoded and rethrown so jamovi displays
#' original variable names.
#'
#' @param b64Map Named character vector from `buildB64Map()`
#' @param expr Expression to evaluate
#' @return The value of `expr`
#' @noRd
decodeB64Conditions <- function(b64Map, expr) {
  tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        warning(decodeB64(conditionMessage(w), b64Map), call. = FALSE)
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        # Re-signaling with message() strips the packageStartupMessage class,
        # which would bypass collectNotices()'s startup-message filter.
        if (inherits(m, "packageStartupMessage")) {
          return()
        }
        # message() appends a newline by default; set appendLF = FALSE to avoid
        # adding an extra newline when re-signaling.
        message(decodeB64(conditionMessage(m), b64Map), appendLF = FALSE)
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) {
      decodedMessage <- decodeB64(conditionMessage(e), b64Map)

      # Base R stop() and jmvcore::reject() produce plain simpleError objects
      # whose full text lives in e$message; editing e$message in place keeps
      # extra fields such as jmvcore::reject()'s $code and original e$call.
      if (inherits(e, "simpleError")) {
        e$message <- decodedMessage
        stop(e)
      }

      # Non-simpleError classes (e.g., rlang/cli errors storing bullet lines in
      # e$body, or other custom S3 errors with custom conditionMessage()
      # methods) cannot be safely edited via e$message alone—keeping e$body
      # would duplicate bullets and leak raw B64 tokens in R and jamovi
      # Developer Mode. Build a plain simpleError holding the full decoded
      # conditionMessage() (which jmvcore's extractErrorMessage() reads from
      # $message) while preserving the original conditionCall(e).
      stop(simpleError(decodedMessage, call = conditionCall(e)))
    }
  )
}
