test_that("a two-market merger satisfies the fixed outside utility pricing equation", {
    fit <- debt_fit(prices = rep(80 + 80/3, 6), shares = rep(1/3, 6),
        margins = rep(.25, 6), ownerPre = rep(LETTERS[1:3], each = 2),
        ownerPost = rep(c("A", "A", "C"), each = 2), marketID = rep(c("1", "2"), 3),
        productID = rep(letters[1:3], each = 2), mktSize = c(1, 1),
        density = "uniform", debtPre = rep(40/9, 6),
        parmsStart = c(-.05, -.05, 1, 1), control.equ = list(NM = FALSE, tol = 1e-10))
    m <- fit@model
    expect_equal(unname(m@pricePre), rep(80 + 80/3, 6), tolerance = 1e-8)
    expect_equal(unname(m@mcPre), rep(80, 6), tolerance = 1e-8)
    # Integrate over CURRENT inside participation x, using its induced density
    # and the probability the other market supplies the remaining earnings.
    p <- matrix(m@pricePost, 2)
    expect_equal(p[1, ], p[2, ], tolerance = 1e-8, ignore_attr = TRUE)
    markup <- p[1, c(1, 3)] - 80
    weight <- c(2, 1) * exp(-.05 * (markup - 80/3))
    rho <- sum(weight) / 3
    share <- weight / sum(weight)
    required <- c(2, 1) * (80/9) / (share * markup)
    for (i in 1:2) {
        moment <- function(k) {
            f <- function(x) {
                y <- pmin(1, pmax(0, required[i] - x))
                x^k * rho / (rho + (1 - rho) * x)^2 *
                    (1 - y) * rho / (rho + (1 - rho) * y)
            }
            edges <- sort(unique(pmin(1, pmax(0, c(0, required[i] - 1, required[i], 1)))))
            sum(vapply(seq_len(length(edges) - 1), function(j)
                integrate(f, edges[j], edges[j + 1], rel.tol = 1e-11)$value, numeric(1)))
        }
        expect_equal(markup[i], 20 / (1 - share[i] * moment(2) / moment(1)), tolerance = 1e-7)
    }
    expect_equal(100 * (sum(share * (80 + markup)) / (80 + 80/3) - 1),
                 5.02379979, tolerance = 1e-7)
})

test_that("single-market pricing and default integrate the same baseline Beta draws", {
    moments <- financial:::.debt_survival_moments
    for (rho in c(.7, 1.4, exp(-10), exp(10))) for (debt in c(0, .35)) {
        # Direct quadrature over the untransformed premerger share.
        limit <- rho * (1 - debt) / (debt + rho * (1 - debt))
        oracle <- function(power) integrate(function(u) {
            denominator <- u + rho * (1 - u)
            dbeta(u, 4, 4) * rho * (1 - u) / denominator * (u / denominator)^power
        }, 0, limit, rel.tol = 1e-10, abs.tol = 1e-14)$value
        z <- moments(1, debt, c(4, 4), log_ratio = log(rho))
        expect_equal(z$g, oracle(0), tolerance = 1e-8)
        expect_equal(z$h, oracle(1), tolerance = 1e-8)
        risk <- moments(1, debt, c(4, 4), log_ratio = log(rho), risk = TRUE)
        expect_equal(risk[["threshold"]], 1 - debt)
        expect_equal(risk[["default"]], pbeta(limit, 4, 4, lower.tail = FALSE))
    }
    # A tiny required inside share can still have substantial default mass.
    risk <- moments(1, 1e-14, c(1, .01), log_ratio = 5, risk = TRUE)
    expect_equal(risk[["default"]], (1e-14 / (1e-14 + exp(5) * (1 - 1e-14)))^.01)
})

test_that("asymmetric market shifts preserve joint solvency under relabeling", {
    moments <- financial:::.debt_survival_moments
    rho <- c(.8, 1.25)
    profit <- c(1.2, .9)
    debt <- 1.45
    # Condition on premerger outside share u in the first market and
    # integrate the probability of covering the shortfall in the second.
    upper <- rho[1] * (sum(profit) - debt) /
        (debt - profit[2] + rho[1] * (sum(profit) - debt))
    survival <- integrate(function(u) {
        x <- rho[1] * (1 - u) / (u + rho[1] * (1 - u))
        y <- (debt - profit[1] * x) / profit[2]
        rho[2] * (1 - y) / (y + rho[2] * (1 - y))
    }, 0, upper, rel.tol = 1e-11)$value
    risk <- moments(profit, debt, c(1, 1), log_ratio = log(rho), risk = TRUE)
    expect_equal(risk[["default"]], 1 - survival, tolerance = 1e-9)
    z <- moments(profit, debt, c(1, 1), log_ratio = log(rho))
    swapped <- moments(rev(profit), debt, c(1, 1), log_ratio = rev(log(rho)))
    expect_equal(z$g, rev(swapped$g), tolerance = 1e-9)
    expect_equal(z$h, rev(swapped$h), tolerance = 1e-9)
})
