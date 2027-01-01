test_that("a branch retains its realized roster and ignores discarded changes", {
    fit <- financial::synthetic_market("logit", "bertrand", seed = 71)
    entry <- antitrust::entrant("E", coef(fit)$meanval[2], calcMC(fit)[2], debt = .01)
    first <- antitrust::counterfactual(entry = entry, exit = "4", label = "entry")
    path <- simulate(fit, antitrust::add_step(first, exit = "E"))
    alternative <- debt_change(debt = c(E = .015), quality = c(E = .05), label = "expand")
    prefix <- antitrust::branch_path(path, "entry")
    resumed <- simulate(prefix, alternative)
    direct <- simulate(fit, antitrust::add_step(first, alternative))
    restored <- antitrust::market_at(path, "entry")
    expect_identical(coef(restored), coef(antitrust::final_result(prefix)))
    refit <- respecify(restored, parameters = coef(restored))
    expect_equal(calcPrices(refit), calcPrices(restored), tolerance = 1e-6)
    standalone <- simulate(restored, alternative)
    expect_identical(antitrust::market_at(prefix, 0), fit)
    expect_equal(calcPrices(resumed), calcPrices(direct))
    expect_equal(calcPrices(standalone, FALSE), calcPrices(antitrust::market_at(resumed, 2)))
    expect_equal(antitrust::market_at(resumed, "expand")@model@debtPre[4], .015)
    expect_false("E" %in% antitrust::market_at(path, 2)@model@productID)
    expect_true(all(check_debt_transition(resumed)$status == "pass"))
    reset <- simulate(antitrust::branch_path(path, 0), first)
    expect_equal(calcPrices(reset), calcPrices(prefix))
    expect_error(simulate(fit, return_path = TRUE), "counterfactual")
    expect_error(simulate(fit, first, return_path = NA), "TRUE or FALSE")
})

test_that("CES records each fixed payment once, including a partial exit after transfer", {
    fit <- antitrust::specify_model(financial::model_spec("debt", "ces", "moncom"),
        parameters = list(meanval = rep(1, 6), gamma = c(4, 5), shareOutParm = c(2, 3)),
        prices = rep(6, 6), ownerPre = rep(c("A", "A", "B"), each = 2), mcPre = rep(3, 6),
        productID = rep(letters[1:3], each = 2), marketID = rep(c("x", "y"), 3),
        mktSize = c(20, 30))
    step <- debt_change(debt = c(.01, .02, .03, .04, .05, .06), ownership = setNames(factor("B"), "a"),
        exit = "a", quality = c(b = .2), costs = c(c = .1),
        entry = antitrust::entrant("D", 1, 3, debt = .07), label = "transfer")
    path <- simulate(fit, step, return_path = TRUE)
    realized <- antitrust::market_at(path, 1)
    expect_equal(realized@model@debtPre, c(.03, .04, .08, .06, .07, 0))
    expect_equal(realized@model@mcPre, c(3, 3, 3.3, 3.3, 3, 3))
    expect_equal(coef(realized)$meanval, c(1.2, 1.2, 1, 1, 1, 1))
    expect_true(all(check_debt_transition(path, "transfer")$status == "pass"))

    stale <- path
    stale@results[[1]]@parameters$meanval[1] <- 1
    expect_false(antitrust::transition_ok(stale))
    expect_equal(antitrust::transition_ok(stale, details = TRUE)$check, "reported_mean_utility")
    unsupported <- path
    unsupported@steps[[1]]@changes$entry[[1]]@extras$unknown <- .01
    expect_identical(antitrust::transition_ok(unsupported), NA)

    # Preserve total debt and firm totals, but book the transfer on the wrong row.
    path@results[[1]]@model@debtPost[3:4] <- c(.05, .09)
    path@results[[1]]@model@slopes$meanval[1] <- 1 + log1p(.2)
    path@results[[1]]@model@slopes$logOutside[1] <- 0
    expect_false(antitrust::transition_ok(path, "transfer"))
    issues <- antitrust::transition_ok(path, details = TRUE)
    expect_setequal(issues$entity[issues$check == "fixed_debt"], c("B:c:x", "B:c:y"))
    report <- check_debt_transition(path)
    failed <- report[report$status == "fail", ]
    expect_setequal(failed$check, c("fixed_debt", "mean_utility", "outside_weight"))
    expect_setequal(failed$entity[failed$check == "fixed_debt"], c("B:c:x", "B:c:y"))
})

test_that("Logit auctions separate additive costs from per-win fees and debt", {
    fit <- financial::synthetic_market("logit", "auction2nd", seed = 71)
    first <- debt_change(debt = c("2" = .01), financing = c("2" = .02), costs = c("2" = .03))
    path <- simulate(fit, antitrust::add_step(first, costs = c("2" = .04)))
    tip <- antitrust::market_at(path, 2)
    expect_equal(unname(calcMC(tip)[2] - calcMC(fit)[2]), .09)
    expect_equal(tip@model@debtPre[2], .01)
    expect_true(all(check_debt_transition(path)$status == "pass"))
    # An unchanged effective cost can conceal an incorrect financing split.
    path@results[[2]]@model@mcPost[2] <- tip@model@mcPre[2] + .01
    path@results[[2]]@model@financingPost[2] <- .01
    path@results[[2]]@diagnostics$before@pricePre[1] <- 0
    expect_true(antitrust::transition_ok(path, 1))
    expect_false(antitrust::transition_ok(path))
    expect_setequal(antitrust::transition_ok(path, 2, details = TRUE)$check,
        c("before_price", "physical_cost", "financing"))
    report <- check_debt_transition(path, 2)
    expect_setequal(report$check[report$status == "fail"],
        c("before_price", "physical_cost", "financing"))
})
