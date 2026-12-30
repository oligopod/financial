.debt_game <- function(d, co, debt = c(.1, .2, .1), ...) {
    pars <- if (d == "ces") list(gamma = 4, meanval = c(1, 1.2, 1.3)) else
        list(alpha = -1, meanval = c(0, .2, .4))
    antitrust::specify_model(financial::model_spec("debt", d, co),
        parameters = c(pars, list(shareOutParm = c(2, 3))),
        prices = c(5, 5.3, 5.5), mcPre = c(3, 3.2, 3.3), ownerPre = LETTERS[1:3],
        productID = letters[1:3], debtPre = debt, mktSize = 10, ...)
}

test_that("calibration recovers effective costs under each conduct and share convention", {
    registry <- financial::supportedModels()
    base <- antitrust::supportedModels()
    models <- subset(base, variant == "standard" & demand %in% c("logit", "ces") &
        conduct %in% c("bertrand", "cournot", "moncom", "auction2nd", "bargaining"))
    expect_setequal(with(subset(registry, family == "debt"), paste(demand, conduct)),
                    with(models, paste(demand, conduct)))
    for (i in seq_len(nrow(models))) {
        d <- models$demand[i]
        co <- models$conduct[i]
        if (d == "logit" && co == "bertrand") next
        fit <- .debt_game(d, co)
        cal <- antitrust::calibrate_model(financial::model_spec("debt", d, co),
            prices = calcPrices(fit), margins = calcMargins(fit), ownerPre = LETTERS[1:3],
            shares = calcShares(fit, revenue = d == "ces", insideOnly = TRUE),
            mktSize = 10, shareOutParm = c(2, 3), debtPre = c(.1, .2, .1))
        expect_equal(unname(calcMC(cal)), c(3, 3.2, 3.3), tolerance = 1e-6)
        expect_equal(cal@parameters[[if (d == "ces") "gamma" else "alpha"]],
                     if (d == "ces") 4 else -1, tolerance = 1e-6)
        deal <- antitrust::simulate(cal, ownerPost = c("A", "A", "C"))
        expect_true(all(antitrust::checkEquilibrium(deal)$status == "pass"))
        deal@model@pricePost[1] <- deal@model@pricePost[1] + .1
        expect_true(any(antitrust::checkEquilibrium(deal)$status == "fail"))
    }
})

test_that("atomistic pricing separates changes in risk from changes in markups", {
    for (d in c("logit", "ces")) {
        fit <- .debt_game(d, "moncom")
        deal <- antitrust::simulate(fit, ownerPost = c("A", "A", "C"), debtPost = c(.2,.2,.2))
        expect_equal(calcPrices(deal), calcPrices(deal, FALSE))
        expect_equal(sum(calcShares(fit, revenue = d == "ces")), .6)
        expect_equal(sum(calcShares(fit, revenue = d != "ces")), 1)
        expect_gt(financial_results(deal)$uncertainty_delta$delta_default_prob[["C"]], 0)
        expect_equal(unname(calcMargins(fit, level = d == "logit")),
                     rep(if (d == "ces") .25 else 1, 3))
    }
})

test_that("actual equity or Nash gains are stationary at the postmerger decisions", {
    # Integrate the original objective directly over U, holding the fitted
    # outside weight fixed. Vary just the first of the merged firm's goods.
    for (d in c("logit", "ces")) for (co in c("cournot", "bargaining", "bertrand")) {
        if ((co == "bertrand" && d == "logit") || (co == "bargaining" && d == "ces")) next
        deal <- antitrust::simulate(.debt_game(d, co), ownerPost = c("A", "A", "C"))
        v <- if (d == "ces") c(1, 1.2, 1.3) else c(0, .2, .4)
        mc <- c(3, 3.2, 3.3)
        p0 <- calcPrices(deal)
        B <- sum(if (d == "ces") v * p0^-3 else exp(v - p0))
        average <- function(fn) integrate(function(u) fn(B * u/(1-u)) * dbeta(u, 2, 3),
            0, 1, rel.tol = 1e-10, abs.tol = 1e-12, subdivisions = 1000L)$value
        q0 <- financial_results(deal)$quantities$post
        objective <- function(delta) {
            if (co == "cournot") {
                q <- q0 + c(delta, 0, 0)
                return(average(function(z) {
                    if (d == "ces") {
                        unit <- (v/q)^.25
                        # Clear the CES budget directly at fixed output.
                        lo <- 0
                        hi <- 10/sum(q * unit)
                        for (i in 1:55) {
                            x <- (lo + hi)/2
                            high <- x^4 * z + x * sum(unit * q) > 10
                            lo <- ifelse(high, lo, x)
                            hi <- ifelse(high, x, hi)
                        }
                        revenue <- x * sum(q[1:2] * unit[1:2])
                    } else {
                        revenue <- sum(q[1:2] * (v[1:2] - log(q[1:2]/(10 - sum(q))))) -
                            log(z) * sum(q[1:2])
                    }
                    pmax(revenue - sum(q[1:2] * mc[1:2]) - .3, 0)
                }))
            }
            p <- calcPrices(deal, FALSE) + c(delta, 0, 0)
            if (co == "bertrand") {
                w <- v * p^-3
                return(average(function(z)
                    pmax(10 * sum(w[1:2] * (1 - mc[1:2]/p[1:2])) / (z + sum(w)) - .3, 0)))
            }
            w <- exp(v - p)
            equity <- function(w) average(function(z)
                pmax(10 * sum(w[1:2] * (p[1:2] - mc[1:2])) / (z + sum(w)) - .3, 0))
            without <- c(0, w[-1])
            (equity(w) - equity(without)) *
                average(function(z) 10 * log((z + sum(w))/(z + sum(without))))
        }
        h <- 1e-4
        left <- objective(-h)
        right <- objective(h)
        expect_lt(abs((right - left)/(2*h)), 2e-5)
        expect_gt(objective(0), max(left, right))
    }
})

test_that("a single bargaining seller retains finite expected outside-option surplus", {
    fit <- antitrust::specify_model(financial::model_spec("debt", "logit", "bargaining"),
        parameters = list(alpha = -1, meanval = 0, shareOutParm = c(.5, 1)),
        prices = 6, mcPre = 3, ownerPre = "A")
    # E[-log U] = 2, E[1-U] = 2/3, E[U(1-U)] = 2/15.
    expect_equal(unname(calcPrices(fit)), 3 + 1/(1/5 + 1/3))
})

test_that("auction debt is paid once by the owner, financing is charged per win", {
    for (d in c("logit", "ces")) {
        fit <- .debt_game(d, "auction2nd", financingPre = c(.1, .2, .3))
        fixed <- antitrust::simulate(fit, debtPost = c(10, 10, 10))
        expect_equal(calcPrices(fixed), calcPrices(fixed, FALSE))
        expect_equal(unname(financial_results(fixed)$uncertainty_delta$default_prob_post), rep(1, 3))
        extra <- antitrust::simulate(fit, financingPost = c(c = .3, a = .5, b = .2))
        expect_equal(unname(calcMC(extra, FALSE)), c(3.5, 3.4, 3.6))
        expect_gt(calcPrices(extra, FALSE)[1], calcPrices(extra)[1])
        expect_lt(financial_results(extra)$quantities$post[1], financial_results(extra)$quantities$pre[1])
        expect_error(antitrust::simulate(fit, financingPost = -1), "financingPost")
    }
    # When the Logit portfolio includes every bid, loss = U. Rent is
    # M * (-log U) and the firm defaults if U > exp(-D/M).
    all <- antitrust::simulate(.debt_game("logit", "auction2nd"), ownerPost = rep("A", 3))
    expect_equal(unname(calcMargins(all, FALSE, level = TRUE)),
                 rep((digamma(5) - digamma(2))/.6, 3))
    expect_equal(financial_results(all)$uncertainty_delta$default_prob_post[["A"]],
                 pbeta(exp(-.4/10), 2, 3, lower.tail = FALSE))
})

test_that("CES auction payments reconstruct state spending and pooled default", {
    # With one portfolio and gamma=2, the state margin is s, the inside
    # revenue share. Outside weight Z relative to the cost index is (1-s)^2/s.
    fit <- antitrust::specify_model(financial::model_spec("debt", "ces", "auction2nd"),
        parameters = list(gamma = 2, meanval = c(1, 1), shareOutParm = c(1, 1)),
        prices = c(5, 5), mcPre = c(3, 3), ownerPre = c("A", "A"), debtPre = c(.1, .15))
    ratio <- 3 / unname(calcPrices(fit)[1])
    s <- function(u) {
        z <- ratio * u/(1-u)
        2 / (2 + z + sqrt(z^2 + 4*z))
    }
    expect_equal(integrate(s, 0, 1)$value * ratio,
                 integrate(function(u) s(u)*(1-s(u)), 0, 1)$value, tolerance = 1e-6)
    expect_equal(financial_results(fit)$uncertainty_delta$default_prob_pre[["A"]],
                 ratio / (ratio + .5))
})

test_that("Cournot calibration permits loss-making states and negative expected margins", {
    spec <- financial::model_spec("debt", "logit", "cournot")
    args <- list(ownerPre = c("1","1","2"), mktSize = 10, debtPre = rep(.3, 3))
    fit <- do.call(antitrust::specify_model, c(list(spec,
        parameters = list(alpha = -1, meanval = c(0,.2,.6), shareOutParm = c(1,1)),
        prices = rep(6, 3), mcPre = c(3,3.3,3.5)), args))
    expect_lt(calcMargins(fit)[3], 0)
    for (missing in c(FALSE, TRUE)) {
        margin <- calcMargins(fit)
        if (missing) margin[2:3] <- NA_real_
        cal <- do.call(antitrust::calibrate_model, c(list(spec, prices = calcPrices(fit),
            shares = calcShares(fit, insideOnly = TRUE), margins = margin, density = "uniform"), args))
        expect_equal(calcMC(cal), calcMC(fit), tolerance = 1e-6)
    }
})

test_that("a CES debt increase can require moving beyond insolvent starting prices", {
    fit <- antitrust::specify_model(financial::model_spec("debt", "ces"),
        parameters = list(gamma = 4, meanval = 1, shareOutParm = c(1,1)),
        prices = 6, mcPre = 3, ownerPre = "A")
    deal <- antitrust::simulate(fit, debtPost = .55)
    p <- unname(calcPrices(deal, FALSE))
    expect_gt(p, 3/(1-.55))
    equity <- function(p) integrate(function(u)
        pmax((1 - 3/p)/(1 + (p/6)^3 * u/(1-u)) - .55, 0),
        0, 1, rel.tol = 1e-10)$value
    expect_gt(equity(p), max(equity(p-.01), equity(p+.01)))
    expect_error(antitrust::simulate(fit, debtPost = 1.1), class = "financial_zero_survival")
})

test_that("CES bargaining scales the solvent Bertrand markup in each market", {
    make <- function(i) {
        rows <- data.frame(marketID = rep(c("b","a"), 2), productID = rep(c("y","x"), each = 2),
            ownerPre = rep(c("B","A"), each = 2), debtPre = c(.02, .01, .04, .05),
            mcPre = 3 + (1:4)/10, bargpowerPre = (1:4)/10, prices = 5)
        do.call(antitrust::specify_model, c(list(financial::model_spec("debt", "ces", "bargaining"),
            parameters = list(gamma = c(b = 4, a = 3), meanval = (1:4)[i], shareOutParm = c(1,1)),
            mktSize = c(b = 11, a = 10)), as.list(rows[i, ])))
    }
    a <- make(1:4)
    b <- make(c(3,1,4,2))
    expect_equal(calcPrices(a), calcPrices(b))
    deal <- antitrust::simulate(a, ownerPost = rep("A", 4))
    o <- calcShares(deal, FALSE, outSideOnly = TRUE)
    expected <- (1 - (4:1)/10) / (1 + c(2,3) * o[,1])
    expect_equal(unname(calcMargins(deal, FALSE)), unname(expected), tolerance = 1e-7)
    expect_true(all(antitrust::checkEquilibrium(deal)$status == "pass"))
})

test_that("auction updates align each per-win expense before aggregating firm payments", {
    fit <- .debt_game("ces", "auction2nd")
    update <- data.frame(productID = c("c","a","b"), marketID = "1",
        financingPost = c(.4,.2,.3), ownerPost = c("C","A","A"), debtPost = c(.2,.1,.2))
    deal <- antitrust::simulate(fit, updates = update)
    expect_equal(unname(calcMC(deal, FALSE)), c(3.2, 3.5, 3.7))
    expect_equal(antitrust::compare(deal, market = FALSE, outcomes = "quantity")$post,
                 unname(financial_results(deal)$quantities$post))
    expect_error(antitrust::simulate(.debt_game("logit", "moncom"), financingPost = rep(.1, 3)),
                 "auction2nd")
    expect_error(financial::model_spec("debt", "ces", "stackelberg"), "Unsupported")
})
