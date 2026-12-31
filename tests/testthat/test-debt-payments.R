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
    row <- stats::setNames(.1, m@labels[2L])
    expect_equal(.debt_payment(m, row, numeric(4), "debt"), c(0,.1,0,0))
    expect_error(debt_change(debt = -1), "finite")
    expect_error(debt_change(financing = Inf), "finite")
    expect_error(simulate(fit, debt_change(debt = c(missing = .01))), "Unknown")
    expect_error(simulate(fit, debt_change(debt = .01)), "active row")
    x <- simulate(fit, debt_change(debt = c(.01,.02,.03,.04),
        ownership = stats::setNames(fit@model@ownerPre[1L], fit@model@labels[2L]),
        exit = fit@model@labels[2L]))
    expect_equal(unname(x@model@debtPost), c(.03,.03,.04))
})

test_that("auction debt affects solvency while per-win financing enters bids", {
    for (fit in financial::synthetic_market("all", "auction2nd", seed = 71)) {
        # Removing every fixed obligation eliminates default at unchanged bids.
        fixed <- simulate(fit, debt_change(debt = numeric(length(fit@model@labels))))
        risk <- financial_results(fixed)$uncertainty_delta
        expect_true(any(risk$threshold_pre < 1))
        expect_true(all(risk$threshold_post == 1))
        expect_true(all(risk$default_prob_post == 0))
        expect_equal(calcMC(fixed, FALSE), calcMC(fixed))
        expect_equal(calcPrices(fixed, FALSE), calcPrices(fixed), tolerance = 1e-6)

        fee <- stats::setNames(.015, fit@model@labels[2L])
        charged <- simulate(fit, debt_change(financing = fee))
        expect_equal(unname(calcMC(charged, FALSE) - calcMC(charged)), c(0, .015, 0, 0))
        expect_gt(max(abs(calcPrices(charged, FALSE) - calcPrices(charged))), 1e-7)
        expect_equal(charged@model@debtPost, fit@model@debtPre)
    }
})
