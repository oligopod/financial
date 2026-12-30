test_that("incumbent obligations persist across all ten games", {
    for (fit in financial::synthetic_market("all", "all", seed = 71)) {
        auction <- fit@spec$conduct == "auction2nd"
        charge <- if (auction) c("2" = .015)
        step <- debt_change(debt = c("1" = .01), financing = charge, label = "refinance")
        x <- simulate(fit, step)
        expected <- fit@model@debtPre
        expected[1] <- .01
        expect_equal(unname(x@model@debtPost), unname(expected))
        expect_equal(unname(calcPrices(x)), unname(calcPrices(fit)), tolerance = 1e-6)
        if (auction) {
            fees <- fit@model@financingPre
            fees[2] <- .015
            direct <- simulate(fit, debtPost = expected, financingPost = fees)
            expect_equal(unname(calcPrices(x, FALSE)), unname(calcPrices(direct, FALSE)), tolerance = 1e-6)
        } else {
            expect_error(simulate(fit, debt_change(financing = c("2" = .01))), "auction2nd")
        }
        path <- simulate(fit, antitrust::add_step(step, quality = c("3" = .01)))
        y <- antitrust::final_result(path)
        expect_equal(unname(y@model@debtPost), unname(expected))
        if (auction) expect_equal(unname(y@model@financingPost), unname(fees))
        expect_true(all(checkEquilibrium(y)$status == "pass"))
    }
})

test_that("fixed debt is never spread across multiple rows implicitly", {
    fit <- financial::synthetic_market("logit","moncom",seed = 71)
    m <- .debt_snapshot(fit)
    m@productID <- c("X","X","Y","Y")
    expect_error(.debt_payment(m, c(X = .1), numeric(4), "debt"), "unique row")
    expect_equal(.debt_payment(m, c("2" = .1), numeric(4), "debt"), c(0,.1,0,0))
    expect_error(debt_change(debt = -1), "finite")
    expect_error(debt_change(financing = Inf), "finite")
    expect_error(simulate(fit, debt_change(debt = c(missing = .01))), "Unknown")
    expect_error(simulate(fit, debt_change(debt = .01)), "active row")
    x <- simulate(fit, debt_change(debt = c(.01,.02,.03,.04),
        ownership = c("2" = "1"), exit = "2"))
    expect_equal(unname(x@model@debtPost), c(.03,.03,.04))
})
