# Internal helpers: argument checks and a session cache ------------------------

# Short description of a value for error messages, e.g. "a function",
# "NA", "the text \"abc\"", "a vector of length 3".
describe_value <- function(x) {
  if (is.null(x)) return("NULL")
  if (is.function(x)) return("a function")
  if (length(x) != 1L) return(paste0("a vector of length ", length(x)))
  if (is.na(x)) return("NA")
  if (is.character(x)) return(paste0("the text \"", x, "\""))
  if (is.numeric(x)) return(format(x))
  paste0("an object of class ", class(x)[1])
}

# Stop unless `x` is a single finite number >= `min` (and <= `max`).
# The message says what was given instead, e.g. "not a function. Did you
# forget to define `ring`?".
check_number <- function(x, name, min = 0, max = Inf) {
  ok <- length(x) == 1L && is.numeric(x) && is.finite(x) && x >= min && x <= max
  if (ok) return(invisible(TRUE))
  range <- if (is.finite(max)) {
    paste0("between ", min, " and ", max)
  } else {
    paste0(">= ", min)
  }
  hint <- if (is.function(x)) {
    paste0(" Did you forget to define `", name, "` before using it?")
  } else {
    ""
  }
  stop("`", name, "` must be a single number ", range, ", not ",
       describe_value(x), ".", hint, call. = FALSE)
}

# Stop unless `x` is TRUE or FALSE
check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop("`", name, "` must be TRUE or FALSE, not ", describe_value(x), ".",
         call. = FALSE)
  }
  invisible(TRUE)
}

# Session cache for slow intermediate results (e.g. the distance to the ocean).
# Values live in memory until R is restarted.
islemapr_cache <- new.env(parent = emptyenv())

cached <- function(key, compute) {
  if (!exists(key, envir = islemapr_cache, inherits = FALSE)) {
    assign(key, compute(), envir = islemapr_cache)
  }
  get(key, envir = islemapr_cache, inherits = FALSE)
}
