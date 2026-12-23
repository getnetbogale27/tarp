## The engine uses fixed seeds, so that a run can be repeated exactly. These
## helpers put the user's own random numbers back afterwards:
##   rng <- .rng_state(); on.exit(.rng_restore(rng)); set.seed(seed)

.rng_state <- function() globalenv()$.Random.seed

.rng_restore <- function(state) {
  g <- globalenv()
  if (!is.null(state)) g$.Random.seed <- state
  else if (exists(".Random.seed", envir = g, inherits = FALSE)) rm(".Random.seed", envir = g)
  invisible()
}
