test_that("supplied debt parameters solve the baseline without calibration", {
    # For uniform premerger shares with zero debt, the sales-weighted
    # participation rate is 2/3. Symmetry then gives a markup of 3/2.
    fit <- antitrust::specify_model(financial::model_spec("debt"),
        parameters = list(alpha = -1, meanval = c(0, 0), shareOutParm = c(1, 1)),
        prices = c(6, 6), mcPre = c(3, 3), ownerPre = c("B", "A"),
        productID = c("b", "a"), debtPre = c(0, 0))
    expect_s4_class(fit, "DebtFit")
    expect_equal(unname(calcMC(fit)), c(3, 3))
    expect_equal(unname(calcPrices(fit)), c(4.5, 4.5), tolerance = 1e-7)
    expect_equal(fit@model@pricePost, fit@model@pricePre)
    expect_equal(unname(calcShares(fit, insideOnly = TRUE)), c(.5, .5))
    expect_equal(unname(calcMargins(fit)), rep(1/3, 2), tolerance = 1e-7)
    expect_identical(fit@diagnostics$route, "specify")
    expect_error(antitrust::simulate(fit, debtPost = c(-1, 0)), "nonnegative")
    deal <- antitrust::simulate(fit, ownerPost = c(b = "A", a = "A"))
    expect_true(all(deal@model@pricePost > fit@model@pricePre))
    expect_equal(deal@model@pricePre, fit@model@pricePre)
    expect_true(all(antitrust::checkEquilibrium(deal)$status == "pass"))
})

test_that("debt specification matches markets by name and keeps product inputs together", {
    d <- data.frame(marketID = rep(c("b", "a"), 2), productID = rep(c("z", "x"), each = 2),
        prices = c(7, 6, 8, 6), mcPre = c(4, 3, 5, 4), ownerPre = rep(c("2", "1"), each = 2),
        debtPre = c(.1, 0, .2, 0), meanval = c(.8, 1, .9, 2))
    construct <- function(d, alpha = c(b = -.5, a = -1), size = c(a = 2, b = 1)) {
        antitrust::specify_model(financial::model_spec("debt"), prices = d$prices,
            ownerPre = d$ownerPre, mcPre = d$mcPre, debtPre = d$debtPre,
            marketID = d$marketID, productID = d$productID, mktSize = size,
            parameters = list(alpha = alpha, meanval = d$meanval, shareOutParm = c(2, 3)))
    }
    first <- construct(d)
    second <- construct(d[c(3, 1, 4, 2), ], c(a = -1, b = -.5), c(b = 1, a = 2))
    expect_equal(first@parameters$alpha, c(-1, -.5))
    expect_equal(unname(calcMC(first)), c(4, 5, 3, 4))
    expect_equal(first@parameters$meanval, c(2, .9, 1, .8))
    expect_equal(first@model@debtPre, c(0, .2, 0, .1))
    expect_equal(first@model@pricePre, second@model@pricePre)
    keys <- transform(d[c("marketID", "productID")], ownerPost = "merged")
    a <- antitrust::simulate(first, updates = keys)
    b <- antitrust::simulate(second, updates = keys[4:1, ])
    expect_equal(a@model@pricePost, b@model@pricePost)
    expect_true(all(antitrust::checkEquilibrium(a)$status == "pass"))
    expect_null(a@diagnostics$uncertainty_delta$error)
    expect_error(construct(d, c(aaa = -.5, b = -1)), "marketID")
    expect_error(construct(d, size = c(1, 0)), "positive")
    expect_error(construct(d[c(1:3, 3), ]), "exactly once")
    expect_error(construct(d[-1, ]), "grid")
    expect_error(construct(transform(d, ownerPre = c("1", "2", "1", "1"))), "same ownerPre")
    keys$ownerPost[1] <- "other"
    expect_error(antitrust::simulate(first, updates = keys), "same ownerPost")
})

test_that("unsuitable primitives fail before solving a specified debt model", {
    spec <- financial::model_spec("debt")
    pars <- list(alpha = -1, meanval = c(0, 0), shareOutParm = c(1, 1))
    make <- function(params = pars, cost = c(2, 2), debt = c(0, 0), ...)
        antitrust::specify_model(spec, parameters = params, mcPre = cost, prices = c(4, 4),
                                ownerPre = c("A", "B"), debtPre = debt, ...)
    expect_error(make(pars[-3]), "shareOutParm")
    expect_error(make(c(pars, list(extra = 0))), "parameters")
    expect_error(make(modifyList(pars, list(alpha = 1))), "negative")
    expect_error(make(modifyList(pars, list(meanval = 0))), "meanval")
    expect_error(make(modifyList(pars, list(shareOutParm = c(1, 0)))), "positive")
    expect_error(make(cost = c(-1, 2)), "nonnegative")
    expect_error(make(cost = c(1, Inf)), "finite")
    expect_error(make(debt = c(1, -1)), "nonnegative")
    expect_error(make(debt = c(3, 3)), class = "financial_zero_survival")
    expect_error(make(ownerPost = c("A", "A")), "unused argument")
})

test_that("supplied models solve the same game in different currency units", {
    solve_game <- function(u) {
        fit <- antitrust::specify_model(financial::model_spec("debt"),
            parameters = list(alpha = -1/u, meanval = c(1, 2), shareOutParm = c(1, 1)),
            prices = c(5, 5)*u, mcPre = c(3, 3)*u, ownerPre = c("A", "B"))
        deal <- antitrust::simulate(fit, ownerPost = c("A", "A"))
        expect_true(all(antitrust::checkEquilibrium(deal)$status == "pass"))
        c(deal@model@pricePre, deal@model@pricePost)/u
    }
    expect_equal(solve_game(1e-8), solve_game(1), tolerance = 1e-7)
})
