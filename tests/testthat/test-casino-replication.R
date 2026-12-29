test_that("the historical calibration reproduces the corrected Figure 6", {
    cal <- financial::casinoCalibration
    d <- cal$products
    games <- names(cal$mktSize)
    expect_equal(unname(cal$mktSize), c(25212.633969, 5301.728358))
    expect_equal(sum(d$debtPre), 533.75)
    expect_equal(sum(d$debtPost), 867.083)
    ctrl <- list(tol = 1e-10, NM = FALSE)
    index <- function(m, inside = FALSE) {
        q <- if (inside) calcShares(m, pre = FALSE, insideOnly = TRUE) else calcShares(m, pre = FALSE)
        i <- if (inside) m@marketID else rep("single", length(q))
        100 * (tapply(q * m@pricePost, i, sum) / tapply(q * m@pricePre, i, sum) - 1)
    }
    base <- vapply(games, function(game) {
        x <- d[d$marketID == game, ]
        specify <- function() antitrust::specify_model(antitrust::model_spec("logit", "bertrand"),
            prices = x$prices, parameters = list(alpha = cal$baseAlpha[[game]],
                meanval = x$baseMeanval), ownerPre = x$ownerPre, labels = x$productID,
            control.equ = ctrl)
        if (game == "slots") {
            expect_warning(logit <- specify(), "Negative marginal costs")
        } else {
            logit <- specify()
        }
        scenario <- antitrust::simulate(logit, ownerPost = x$ownerPost)
        if (game == "slots") expect_equal(sum(scenario@mcPre < 0), 3L)
        as.numeric(index(scenario))
    }, numeric(1))
    fit <- antitrust::specify_model(financial::model_spec("debt"),
        parameters = list(alpha = cal$alpha, meanval = d$meanval, shareOutParm = cal$shareOutParm),
        prices = d$prices, mcPre = d$mcPre, productID = d$productID, marketID = d$marketID,
        ownerPre = d$ownerPre, debtPre = d$debtPre, mktSize = cal$mktSize, control.equ = ctrl)
    expect_equal(sum(calcMC(fit) == 0), 3L)
    fixed <- antitrust::simulate(fit, updates = d[c("productID", "marketID", "ownerPost")])
    observed <- antitrust::simulate(fixed, updates = d[c("productID", "marketID", "debtPost")])
    for (x in list(fit, fixed, observed)) {
        expect_equal(x@model@pricePre, fit@model@pricePre)
        expect_true(all(antitrust::checkEquilibrium(x)$status == "pass"))
        expect_null(financial_results(x)$uncertainty_delta$error)
    }
    by_game <- rbind(base, index(fixed@model, TRUE)[games], index(observed@model, TRUE)[games])
    actual <- cbind(by_game, by_game %*% cal$mktSize / sum(cal$mktSize))
    # Independent solutions using direct Gaussian integration over baseline
    # Beta draws, 64 and 96 nodes, splitting at solvency boundaries.
    expected <- rbind(c(3.670848687, .364365177, 3.096362574),
                      c(3.864637929, 1.051548306, 3.375876707),
                      c(5.072245401, 1.094342120, 4.381103230))
    expect_lt(max(abs(actual - expected)), 1e-5)
})
