# Each test leaves the session's own random number state as it found it.
keep_state <- function(env = parent.frame()) {
  name <- ".Random.seed"
  had <- exists(name, envir = globalenv(), inherits = FALSE)
  old <- if (had) get(name, envir = globalenv())
  put_back <- function() {
    if (had) {
      assign(name, old, envir = globalenv())
    } else if (exists(name, envir = globalenv(), inherits = FALSE)) {
      rm(list = name, envir = globalenv())
    }
  }
  do.call(on.exit, list(as.call(list(put_back)), add = TRUE), envir = env)
}

test_that("a seed gives the numbers set.seed() gives", {
  keep_state()
  set.seed(42)
  expected <- list(stats::rnorm(3), sample(10))
  expect_identical(with_seed(42, list(stats::rnorm(3), sample(10))), expected)
})

test_that("the caller's random numbers carry on as if nothing had run", {
  keep_state()
  set.seed(7)
  expected <- stats::runif(2)
  set.seed(7)
  first <- stats::runif(1)
  with_seed(1, stats::runif(100))
  expect_identical(c(first, stats::runif(1)), expected)
})

test_that("the state comes back after an error", {
  keep_state()
  set.seed(7)
  before <- get(".Random.seed", envir = globalenv())
  expect_error(with_seed(1, {
    stats::runif(1)
    stop("no")
  }), "no")
  expect_identical(get(".Random.seed", envir = globalenv()), before)
})

test_that("a session with no random state is left without one", {
  keep_state()
  set.seed(1)
  rm(".Random.seed", envir = globalenv())
  with_seed(1, stats::runif(1))
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("another generator changes nothing, and is put back", {
  keep_state()
  expected <- with_seed(3, c(stats::rnorm(2), sample(5)))
  kinds <- c("Wichmann-Hill", "Box-Muller", "Rejection")
  RNGkind(kinds[1], kinds[2], kinds[3])
  expect_identical(with_seed(3, c(stats::rnorm(2), sample(5))), expected)
  expect_identical(RNGkind(), kinds)
})

test_that("a NULL seed uses the caller's own random numbers", {
  keep_state()
  set.seed(5)
  expected <- stats::runif(2)
  set.seed(5)
  expect_identical(c(with_seed(NULL, stats::runif(1)), stats::runif(1)), expected)
})
