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

test_that("zero-profit coordinates retain their own unconditional moments", {
    for (p in list(1:3, c(3, 1, 2))) {
        A <- c(1, 1, 0)[p]
        z <- moments(A, 1, c(1, 1))
        expect_equal(z$g, c(1/3, 1/3, 1/4)[p], tolerance = 1e-12)
        expect_equal(z$h, rep(1/12, 3), tolerance = 1e-12)
        expect_equal(moments(A, 1, c(1, 1), risk = TRUE),
                     c(threshold = NA_real_, default = .5), tolerance = 1e-12)
    }
    # One active market. Its solvent mass is lost by subtracting default from 1.
    z <- moments(c(0, 1, 0), .999, c(8, 1))
    expect_lt(relative(z$g[c(1, 3)], rep(.001^8 / 9, 2)), 1e-12)
    expect_true(is.na(moments(c(0, 1, 0), .999, c(8, 1), risk = TRUE)["threshold"]))
})

test_that("a sub-cell uniform market contributes at its own scale", {
    e <- 1e-7
    A <- c(1, e, 1)
    z <- moments(A, sum(A) / 2, c(1, 1))
    # Conditional on inside share x, survival of the other two uniforms is
    # 1/2 + e*(x-1/2) - e^2*(x-1/2)*abs(x-1/2)/2.
    expect_equal(z$g[2], 1/4 + e/12 - e^2/64, tolerance = 1e-12)
    expect_equal(z$h, rep(1/12, 3), tolerance = 1e-12)
    expect_equal(moments(A, sum(A)/2, c(1, 1), risk = TRUE)[["default"]], .5)
})

test_that("rare solvent states give the Dirichlet simplex pricing ratio", {
    # Conditional on sum(U) <= 1, U and the slack follow Dirichlet(a,a,a,1).
    a <- 15
    z <- moments(rep(1, 3), 2, c(a, 1))
    p <- exp(3 * lgamma(a + 1) - lgamma(3*a + 1))
    expect_lt(relative(z$g, p * (2*a + 1)/(3*a + 1)), 1e-7)
    expect_lt(relative(z$h / z$g, a/(3*a + 2)), 1e-7)
})

test_that("very large shifts preserve the excluded tail for either focal market", {
    # Beta(1,.01) inside shares equal t^100 for uniform t.
    exact <- integrate(function(t) plogis(-45 - qlogis(.2 + .5*t^100))^.01,
                       0, 1, rel.tol = 1e-12)$value
    for (axis in 1:2) {
        z <- moments(c(1, .5), .8, c(1, .01), focal = axis, risk = TRUE, log_ratio = c(45, 0))
        expect_equal(z[["default"]], exact, tolerance = 1e-10)
    }
    # Integrate the single-market moment using the uniform quantile directly.
    h <- integrate(function(t) {
        v <- plogis(qlogis(t^100) + 45)
        v * (1 - v)
    }, plogis(-45)^.01, 1, rel.tol = 1e-12)$value
    expect_equal(moments(1, .5, c(1, .01), log_ratio = 45)$h, h, tolerance = 1e-10)
})

test_that("symmetric Beta tails preserve symmetry at the solvent boundary", {
    for (a in c(.1, 1e-5, 1e5)) {
        z <- moments(c(1, 1), 1, c(a, a))
        expect_equal(z$g[1], z$g[2], tolerance = 1e-9)
        # Reflection splits each symmetric h moment equally.
        expect_equal(z$h, rep(a / (4 * (2*a + 1)), 2), tolerance = 1e-9)
        expect_equal(moments(c(1, 1), 1, c(a, a), risk = TRUE)[["default"]], .5,
                     tolerance = 1e-9)
    }
    expect_lt(length(financial:::.debt_logit_breaks(c(1e5, 1e5))), 300)
})

test_that("underflowed share arguments preserve default risk and mixed-sign symmetry", {
    risk <- moments(1, .5, c(1, .001), risk = TRUE, log_ratio = 1000)
    expect_equal(risk[["default"]], exp(-1), tolerance = 1e-12)
    # The solvent event compares two iid continuous shares.
    signed <- moments(c(1, -1), 0, c(.001, .001), risk = TRUE,
                      control = list(relTol = c(t = 1e-9), absTol = c(a = 1e-14)))
    expect_equal(signed[["default"]], .5, tolerance = 1e-10)
})

test_that("uniform simplex shortcut respects the first face of the cube", {
    A <- c(.5, 1, 1.5, 2)
    for (surplus in c(.25, .5, .8)) {
        D <- sum(A) - surplus
        ref <- oracle_uniform_moments(A, D)
        z <- moments(A, D, c(1, 1))
        tol <- if (surplus <= min(A)) 1e-12 else 1e-7
        expect_lt(relative(c(z$g, z$h), c(ref$g, ref$h)), tol)
        risk <- moments(A, D, c(1, 1), risk = TRUE)
        expect_equal(risk[["default"]], 1 - ref$survival, tolerance = tol)
        grid <- financial:::.debt_convolution_moments(A, D, c(1, 1), numeric(4),
                                                      FALSE, 1e-7, 1e-14)
        expect_lt(relative(c(z$g, z$h), c(grid$g, grid$h)), 1e-7)
    }
})

test_that("markets narrower than a grid cell keep their mass and converge", {
    # A merging firm's profits from a Monte Carlo draw with partial overlap:
    # in two markets the firm is nominally absent (inside share 1e-3), so
    # those markets span one or two cells of the coarse grids. Placing the
    # second support end used to erase mass the first had put in the same
    # cell, and the grid error then decayed too slowly for the stopping rule.
    profit <- c(50.753942617, 0.044284455, 83.675371188, 0.029408208, 23.428080476)
    debt <- 82.852297
    exact <- oracle_uniform_moments(profit, debt, rel.tol = 1e-9)
    z <- moments(profit, debt, c(1, 1))
    expect_lt(relative(c(z$g, z$h), c(exact$g, exact$h)), 1e-6)
    expect_lt(relative(z$h / z$g, exact$h / exact$g), 1e-6)
})
