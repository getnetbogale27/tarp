## =====================================================================
## The peers of a country: its geographic neighbours, or its region
## =====================================================================
## The cross-sectional score compares a country with its peers in the same
## year. In the paper (main-text Section 3.3) the peers are its geographic
## neighbours: the countries that share a land border with it, topped up with
## the nearest other countries to at least eight. The rule and the two input
## files (inst/geo) are those of the paper's pipeline (R/00_setup.R) and, for
## the simulated benchmark, of its simulation (R/sim_generator.R: sim_map and
## sim_neighbours). A panel whose neighbours are not known uses its regions.
##
## A panel carries its peers in P$nb: a list, named by country, of the names
## of its neighbours. P$nb = NULL means that the regions are used.

TARP_MIN_NEIGHBOURS <- 8

.inst_file <- function(...) {
  f <- system.file(..., package = utils::packageName())
  if (!nzchar(f))                                    # loaded from source (pkgload)
    f <- file.path(getNamespaceInfo(asNamespace(utils::packageName()), "path"), "inst", ...)
  f
}

## borders: logical country x country matrix; dist: distances, same order
.neighbour_list <- function(borders, dist, k = TARP_MIN_NEIGHBOURS) {
  ctry <- rownames(borders)
  nb <- lapply(seq_along(ctry), function(i) {
    p <- unname(which(borders[i, ]))
    if (length(p) < k) {
      o <- order(dist[i, ]); o <- o[!(o %in% c(i, p))]
      p <- c(p, utils::head(o, k - length(p)))
    }
    ctry[p]
  })
  stats::setNames(nb, ctry)
}

## ---- names of African countries, as files write them --------------------
.country_key <- function(x) {
  x <- enc2utf8(as.character(x))
  ## accented letters and the curly apostrophe, written as codes so that the
  ## file is read the same way on every system
  x <- chartr("\u00f4\u00e9\u00e8\u00e3\u00ed\u00e7\u00d4\u00c9\u00c3\u00cd\u2019", "oeeaicOEAI'", x)
  x <- gsub("[^a-z]+", " ", tolower(gsub("&", " and ", x, fixed = TRUE)))
  trimws(gsub("\\b(the|of)\\b *", "", x, perl = TRUE))
}

## other common names -> the name in inst/geo
.COUNTRY_ALIASES <- c(
  "central african republic" = "CAR", "central african rep" = "CAR",
  "cape verde" = "Cabo Verde", "ivory coast" = "Cote d'Ivoire", "swaziland" = "Eswatini",
  "kingdom eswatini" = "Eswatini", "egypt arab rep" = "Egypt", "gambia the" = "Gambia",
  "united republic tanzania" = "Tanzania", "tanzania united republic" = "Tanzania",
  "republic congo" = "Congo", "congo rep" = "Congo", "congo republic" = "Congo",
  "congo brazzaville" = "Congo",
  "dr congo" = "DRC", "drc" = "DRC", "d r congo" = "DRC", "congo dem rep" = "DRC",
  "congo dr" = "DRC", "democratic republic congo" = "DRC", "congo democratic republic" = "DRC",
  "dem rep congo" = "DRC", "congo kinshasa" = "DRC")

.africa_geo <- function() {
  list(borders = utils::read.csv(.inst_file("geo", "africa_borders.csv"), stringsAsFactors = FALSE),
       centroids = utils::read.csv(.inst_file("geo", "africa_centroids.csv"), stringsAsFactors = FALSE))
}

## the name in inst/geo of each country, NA where there is none
.match_african <- function(countries, known = .africa_geo()$centroids$country) {
  k <- .country_key(countries)
  out <- known[match(k, .country_key(known))]
  al <- .COUNTRY_ALIASES
  al[al == "DRC"] <- grep("^(DR|Dem)|Democratic", known, value = TRUE)[1]
  miss <- is.na(out)
  out[miss] <- unname(al[k[miss]])
  out
}

#' The geographic neighbours of African countries
#'
#' The neighbours used by the cross-sectional score in the paper: the countries
#' that share a land border, topped up with the nearest others (by the distance
#' between centroids) to at least eight. Only the countries given can be
#' neighbours, so a panel of some African countries gets neighbours among
#' those.
#'
#' @param countries Names of countries. Common alternative names are recognised
#'   (for example Cape Verde, Ivory Coast, Swaziland).
#' @return A list named by country, each element the names of its neighbours; or
#'   `NULL` (neighbours not known) unless every country is recognised as a
#'   different African country. [tarp_unknown_countries()] names those that are not.
#' @examples
#' tarp_neighbours(c("Kenya", "Uganda", "Tanzania", "Rwanda", "Burundi"))
#' tarp_neighbours(c("Kenya", "France"))   # NULL: France is not known
#' @export
tarp_neighbours <- function(countries) {
  countries <- unique(trimws(as.character(countries)))
  g <- .africa_geo()
  m <- .match_african(countries, g$centroids$country)
  if (!length(m) || anyNA(m) || anyDuplicated(m)) return(NULL)
  cen <- g$centroids[match(m, g$centroids$country), ]; rad <- pi / 180
  hav <- function(i, j) {
    p1 <- cen$lat[i] * rad; p2 <- cen$lat[j] * rad
    a <- sin((p2 - p1) / 2)^2 + cos(p1) * cos(p2) * sin((cen$lon[j] - cen$lon[i]) * rad / 2)^2
    6371 * 2 * asin(pmin(1, sqrt(a)))
  }
  n <- length(m); D <- outer(seq_len(n), seq_len(n), hav)
  A <- matrix(FALSE, n, n, dimnames = list(countries, countries))
  b <- cbind(match(g$borders$country_a, m), match(g$borders$country_b, m))
  b <- b[stats::complete.cases(b), , drop = FALSE]
  A[b] <- TRUE
  .neighbour_list(A | t(A), D)
}

#' Countries whose geographic neighbours are not known
#'
#' When [tarp_neighbours()] gives `NULL`, this names the countries it did not recognise.
#'
#' @param countries Names of countries.
#' @return Those that are not recognised as one of the 54 African countries of
#'   the paper.
#' @examples
#' tarp_unknown_countries(c("Kenya", "Ivory Coast", "France"))
#' @export
tarp_unknown_countries <- function(countries) {
  countries <- unique(trimws(as.character(countries)))
  countries[is.na(.match_african(countries))]
}

## ---- the simulated benchmark: neighbours on its synthetic map -----------
## Every point of a grid belongs to the nearest country and is land within
## `land` units of it; two countries with adjacent land points share a border.
## Same rule, grid and result as sim_map() and sim_neighbours() of the paper.
.map_neighbours <- function(ctry, res = 0.125, land = 4, pad = 6) {
  gx <- seq(floor(min(ctry$x)) - pad, ceiling(max(ctry$x)) + pad, by = res)
  gy <- seq(floor(min(ctry$y)) - pad, ceiling(max(ctry$y)) + pad, by = res)
  G <- expand.grid(x = gx, y = gy)
  best <- rep(Inf, nrow(G)); own <- rep(NA_integer_, nrow(G))
  for (i in seq_len(nrow(ctry))) {
    d <- (G$x - ctry$x[i])^2 + (G$y - ctry$y[i])^2
    w <- d < best; best[w] <- d[w]; own[w] <- i
  }
  own[best > land^2] <- NA
  O <- matrix(own, length(gx), length(gy))
  n <- nrow(ctry); B <- matrix(FALSE, n, n, dimnames = list(ctry$country, ctry$country))
  pair <- function(a, b) { k <- !is.na(a) & !is.na(b) & a != b; cbind(a[k], b[k]) }
  E <- unique(rbind(pair(O[-1, ], O[-nrow(O), ]), pair(O[, -1], O[, -ncol(O)])))
  B[E] <- TRUE; B[E[, 2:1, drop = FALSE]] <- TRUE
  .neighbour_list(B, as.matrix(stats::dist(ctry[, c("x", "y")])))
}

## ---- the peers of a panel -------------------------------------------------
## Give a panel its peers. nb: a neighbour list, or NULL for the regions.
.set_peers <- function(P, nb = NULL) {
  if (!is.null(nb)) {
    lost <- setdiff(P$countries, names(nb))
    if (length(lost)) stop("No neighbours given for: ", paste(utils::head(lost, 5), collapse = ", "), call. = FALSE)
  }
  P$nb <- nb
  P
}

## which peers a panel uses: "neighbours", "region" or "all" (no region column)
.peer_rule <- function(P) {
  if (!is.null(P$nb)) "neighbours" else if (identical(P$has_region, FALSE)) "all" else "region"
}

.peer_words <- function(rule) {
  switch(rule, neighbours = "its neighbouring countries", region = "countries in the same region",
         "the other countries")
}
