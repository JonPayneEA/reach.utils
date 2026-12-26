#' Run code under a fixed random seed
#'
#' Sets the seed, runs the code, then puts the caller's random number state back as it was, even
#' if the code stops with an error. The same seed gives the same numbers in every session: the
#' generators are fixed too, to R's defaults since version 3.6.0 (Mersenne-Twister, Inversion and
#' Rejection), whatever [RNGkind()] the caller has chosen.
#'
#' @param seed A number for [set.seed()], or `NULL` to run the code on the caller's own random
#'   numbers, which it then uses up as usual.
#' @param expr The code to run.
#' @return The value of `expr`.
#' @export
#' @examples
#' with_seed(1, rnorm(2))
#' with_seed(1, rnorm(2)) # the same again
with_seed <- function(seed, expr) {
  if (is.null(seed)) {
    return(expr)
  }
  name <- ".Random.seed"
  had <- exists(name, envir = globalenv(), inherits = FALSE)
  old <- if (had) get(name, envir = globalenv(), inherits = FALSE)
  on.exit({
    if (had) {
      assign(name, old, envir = globalenv())
    } else if (exists(name, envir = globalenv(), inherits = FALSE)) {
      rm(list = name, envir = globalenv())
    }
  }, add = TRUE)
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
           sample.kind = "Rejection")
  force(expr)
}
