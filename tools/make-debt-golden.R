# Record equilibria from a reference revision of financial. Run from the
# package root with that revision installed:
#   Rscript tools/make-debt-golden.R
source("tools/debt-mc-cases.R")
specs <- list(
    list(seed = 101, n = 1, f = 3, shape = c(1, 1)),
    list(seed = 102, n = 1, f = 4, shape = c(3, 6)),
    list(seed = 103, n = 1, f = 5, shape = c(6, 3)),
    list(seed = 104, n = 1, f = 4, shape = c(6, 3), delta = .5),
    list(seed = 201, n = 2, f = 3, shape = c(1, 1)),
    list(seed = 202, n = 2, f = 4, shape = c(1, 1), partial = TRUE),
    list(seed = 203, n = 2, f = 4, shape = c(6, 3), partial = TRUE),
    list(seed = 204, n = 2, f = 3, shape = c(3, 6)),
    list(seed = 205, n = 2, f = 4, shape = c(1, 1), delta = .2),
    list(seed = 206, n = 2, f = 3, shape = c(6, 3), delta = .2),
    # The reference solver printed BB "Error :" lines on this market.
    list(seed = 203, n = 1, f = 4, shape = c(1, 1), noisy = TRUE))
golden <- lapply(specs, function(s) {
    case <- debt_mc_case(s$seed, s$n, s$f, s$shape, isTRUE(s$partial), if (is.null(s$delta)) 0 else s$delta)
    elapsed <- system.time(sol <- tryCatch(debt_mc_solve(case), error = function(e) e))[["elapsed"]]
    if (inherits(sol, "error")) {
        cat(sprintf("seed %d markets %d: reference revision fails: %s\n", s$seed, s$n, conditionMessage(sol)))
        return(list(spec = s, case = case, error = conditionMessage(sol), revision = "71a37b0"))
    }
    stopifnot(all(antitrust::checkEquilibrium(sol$post, tolerance = 1e-6)$status == "pass"))
    cat(sprintf("seed %d markets %d firms %d shape (%g,%g) %.2fs\n", s$seed, s$n, s$f, s$shape[1], s$shape[2], elapsed))
    list(spec = s, case = case, key = sol$key, pricePre = sol$pricePre, pricePost = sol$pricePost,
         revision = "71a37b0", elapsed = elapsed)
})
saveRDS(golden, "tests/testthat/fixtures/debt-golden.rds", version = 2)
