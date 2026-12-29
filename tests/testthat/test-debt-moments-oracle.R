# Permanent checks of the deterministic moment rules against oracles in
# helper-debt-oracles.R, which use different coordinates and nested
# adaptive quadrature or exact inclusion-exclusion.
moments <- function(...) financial:::.debt_survival_moments(...)
relative <- function(x, y) max(abs(x - y) / pmax(abs(y), 1e-300))

test_that("Gauss-Kronrod 21/10 constants integrate polynomials exactly", {
    rule <- financial:::.gk21
    exact <- function(d) if (d %% 2) 0 else 2 / (d + 1)
    expect_equal(sum(rule$k), 2, tolerance = 1e-15)
    for (d in 0:31) expect_lt(abs(sum(rule$k * rule$x^d) - exact(d)), 1e-15)
    for (d in 0:19) expect_lt(abs(sum(rule$g * rule$x^d) - exact(d)), 1e-15)
})

test_that("two-market moments match nested quadrature across laws, shifts and supports", {
    cases <- list(list(A = c(1, .5), D = .8), list(A = c(.5, 1), D = .8),
                  list(A = c(1, .5), D = .1), list(A = c(1, .5), D = 1.3))
    for (shape in list(c(1, 1), c(3, 6), c(6, 3), c(.5, .7))) {
        for (lr in list(c(0, 0), c(.05, -.5), c(2, -3), c(-3, 2.5))) {
            for (x in cases) {
                oracle <- oracle_debt_moments(x$A, x$D, shape, lr)
                z <- moments(x$A, x$D, shape, log_ratio = lr)
                expect_lt(relative(c(z$g, z$h), c(oracle$g, oracle$h)), 1e-9)
                risk <- moments(x$A, x$D, shape, log_ratio = lr, risk = TRUE)
                expect_lt(abs(risk[["default"]] - (1 - oracle$survival)), 1e-10)
            }
        }
    }
})

test_that("two-market moments handle mixed-sign profits", {
    for (x in list(list(A = c(2, -.3), D = .9), list(A = c(-.4, 1.5), D = .5))) {
        for (shape in list(c(1, 1), c(6, 3))) {
            oracle <- oracle_debt_moments(x$A, x$D, shape, c(.3, -.2))
            z <- moments(x$A, x$D, shape, log_ratio = c(.3, -.2))
            expect_lt(relative(c(z$g, z$h), c(oracle$g, oracle$h)), 1e-9)
        }
    }
})

test_that("tiny solvent mass keeps relative accuracy", {
    # Solvency requires an outside share far in the left tail, so the
    # moments are of order 1e-12. Pricing uses their ratio.
    oracle <- oracle_debt_moments(c(1, .5), 1.3, c(6, 3), c(-3, 2.5))
    z <- moments(c(1, .5), 1.3, c(6, 3), log_ratio = c(-3, 2.5))
    expect_lt(max(oracle$g), 1e-8)
    expect_lt(relative(z$h / z$g, oracle$h / oracle$g), 1e-8)
})

test_that("three to six uniform markets match exact inclusion-exclusion with clipping", {
    # These supports cross the unit cube's faces, where the unclipped closed
    # form used by the legacy Monte Carlo code of the debt merger paper fails.
    profits <- list(c(1, .6, .4), c(.7, 1.2, .3, .9), c(.5, .8, 1.1, .4, .6), c(.9, .4, .7, 1, .3, .5))
    for (A in profits) {
        D <- .55 * sum(A)
        exact <- oracle_uniform_moments(A, D)
        z <- moments(A, D, c(1, 1))
        expect_lt(relative(c(z$g, z$h), c(exact$g, exact$h)), 1e-8)
        risk <- moments(A, D, c(1, 1), risk = TRUE)
        expect_lt(abs(risk[["default"]] - (1 - exact$survival)), 1e-7)
    }
})

test_that("the clipped identity differs from the unclipped legacy closed form", {
    # Legacy focal integral for two uniform markets: inclusion-exclusion of
    # cutoff polynomials without positive parts.
    A <- c(1, .5)
    D <- 1.3
    cutoff <- function(u2) (sum(A) - D - A[2] * u2) / A[1]
    poly <- function(x) 6 / factorial(3) * x^3
    legacy_h <- -(A[2] / A[1]) * beta(2, 2) * ((poly(cutoff(1)) - 12 / factorial(4) * cutoff(1)^4) -
        (poly(cutoff(0)) - 12 / factorial(4) * cutoff(0)^4))
    exact <- oracle_uniform_moments(A, D)
    expect_gt(abs(legacy_h - exact$h[1]) / exact$h[1], .1)
    expect_lt(relative(moments(A, D, c(1, 1))$h, exact$h), 1e-12)
})

test_that("three shifted markets match nested quadrature for each law", {
    A <- c(1, .6, .4)
    for (shape in list(c(1, 1), c(6, 3))) {
        lr <- c(1.5, -2, 0)
        oracle <- oracle_debt_moments(A, 1, shape, lr)
        z <- moments(A, 1, shape, log_ratio = lr)
        expect_lt(relative(c(z$g, z$h), c(oracle$g, oracle$h)), 1e-8)
    }
})

test_that("convolution agrees with the two-market rule and is symmetric in markets", {
    z <- moments(c(1, .5), .8, c(6, 3), log_ratio = c(.3, -.4))
    conv <- financial:::.debt_convolution_moments(c(1, .5), .8, c(6, 3), c(.3, -.4),
        FALSE, 1e-9, 1e-15)
    expect_lt(relative(c(conv$g, conv$h), c(z$g, z$h)), 1e-9)
    A <- c(1, .6, .4, .9)
    lr <- c(.1, -.3, .2, 0)
    p <- c(3, 1, 4, 2)
    base <- moments(A, 1.4, c(1, 1), log_ratio = lr)
    swapped <- moments(A[p], 1.4, c(1, 1), log_ratio = lr[p])
    expect_equal(c(swapped$g, swapped$h), c(base$g[p], base$h[p]), tolerance = 1e-12)
})

test_that("pricing ratios are smooth in profits", {
    # Fixed rules make h/g differentiable between kinks; adaptive meshes
    # that change with the inputs do not, which breaks Newton steps.
    ratio <- function(A, lr) { z <- moments(A, .8 * sum(A) / 1.5, c(6, 3), log_ratio = lr); z$h / z$g }
    for (A in list(c(1, .5), c(1, .5, .3))) {
        lr <- c(.2, -.1, .05)[seq_along(A)]
        slope <- function(step) (ratio(A + c(step, 0 * A[-1]), lr) - ratio(A - c(step, 0 * A[-1]), lr)) / (2 * step)
        expect_lt(relative(slope(1e-5), slope(1e-4)), 1e-4)
    }
})
