test_that("one draw preserves primitives across conduct, simulation and model order", {
    set.seed(2026)
    before <- .Random.seed
    fits <- financial::synthetic_market("all", "all", seed = 71, n_firms = 3,
        n_products = c(1,2,1), cost_rule = "uniform")
    expect_identical(.Random.seed, before)
    registry <- financial::supportedModels()
    expect_identical(registry$observed_synthetic, registry$family == "debt")
    expect_setequal(names(fits), with(subset(registry, family == "debt"),
                                      paste(demand, conduct, sep = "::")))
    draw <- fits[[1]]@diagnostics$synthetic$market
    s <- draw$shares
    k <- draw$observed$reference_margin
    benchmark <- draw$costs / (1 - k)
    D <- .1 * k * benchmark[5] * s
    for (fit in fits) {
        d <- fit@spec$demand
        common <- fits[[paste0(d, "::bertrand")]]
        expect_identical(fit@diagnostics$synthetic$market, draw)
        expect_identical(fit@parameters, common@parameters)
        expect_equal(fit@parameters$referencePrices, benchmark)
        expect_equal(fit@model@debtPre, D)
        expect_equal(fit@model@mcPre, draw$costs)
        expect_identical(fit@model@ownerPre, c("1","2","2","3","4"))
        deal <- antitrust::simulate(fit, ownerPost = c("1","1","1","3","4"))
        expect_true(all(antitrust::checkEquilibrium(deal)$status == "pass"))
        expect_identical(deal@parameters, fit@parameters)
        if (fit@spec$conduct %in% c("bertrand", "bargaining", "moncom")) {
            # Reconstruct the default event from the design, without
            # normalizing the shock at either solved price vector.
            risk <- financial_results(deal)$uncertainty_delta
            for (pre in c(TRUE, FALSE)) {
                p <- unname(calcPrices(deal, pre))
                w <- if (d == "ces") s * (p / benchmark)^(1 - 1/k) else
                    s * exp((benchmark - p)/(k * benchmark[5]))
                own <- if (pre) 1 else 1:3
                gross <- (p - draw$costs) * w * (if (d == "ces") benchmark[5] / p else 1)
                odds <- sum(gross[own]) / sum(D[own]) - sum(w)
                actual <- if (pre) risk$default_prob_pre else risk$default_prob_post
                expect_equal(actual[["1"]], pbeta(odds/(1 + odds), 4, 6, lower.tail = FALSE),
                             tolerance = 1e-9)
            }
        }
    }
    reordered <- financial::synthetic_market("ces", conduct = c("auction2nd", "bertrand"),
        market = draw)
    for (key in names(reordered))
        expect_equal(calcPrices(reordered[[key]]), calcPrices(fits[[key]]))
    single <- financial::synthetic_market("logit", "cournot", seed = 71, n_firms = 3,
        n_products = c(1,2,1), cost_rule = "uniform")
    expect_identical(single@parameters, fits[["logit::cournot"]]@parameters)
    expect_equal(calcPrices(single), calcPrices(fits[["logit::cournot"]]))
})

test_that("observed inversion retains conditional shares, portfolio costs and reference margin", {
    s <- c(.25,.20,.32,.23)
    cost <- c(73,79,81,68)
    market <- antitrust::fake_market(n_firms = 2, n_products = c(2,1),
        shares = s, costs = cost, reference_margin = .2, seed = 35)
    fits <- financial::synthetic_market("all", "all", "observed", market = market,
        financingPre = 1:4, bargpowerPre = c(.1,.2,.3,.4))
    for (fit in fits) {
        effective <- if (fit@spec$conduct == "auction2nd") cost + 1:4 else cost
        expect_equal(unname(calcMC(fit)), effective)
        expect_equal(unname(calcShares(fit, insideOnly = TRUE,
            revenue = fit@spec$demand == "ces")), s, tolerance = 1e-6)
        expect_equal(unname(calcPrices(fit)[4]), effective[4]/.8, tolerance = 1e-6)
        expect_true(all(antitrust::checkEquilibrium(fit)$status == "pass"))
    }
    # CES auction expected payments, rather than effective bids, anchor
    # the outside option in an ordinary observed market.
    auction <- fits[["ces::auction2nd"]]
    expect_equal(calcPrices(antitrust::simulate(auction), FALSE), calcPrices(auction),
                 tolerance = 1e-7)
})

test_that("a payment cannot be moved to another owner by character sorting", {
    cost <- 60 + 1:12
    debt <- (1:12)/1000
    fits <- financial::synthetic_market("all", "moncom", seed = 4,
        n_firms = 10, n_products = c(2, rep(1,9)), costs = cost, debtPre = debt)
    for (fit in fits) {
        i <- as.integer(fit@model@productID)
        expect_equal(fit@model@debtPre, debt[i])
        expect_equal(unname(calcMC(fit)), cost[i])
        expect_equal(fit@model@ownerPre, as.character(c(1,1:11)[i]))
    }
})

test_that("a rejected model rejects its entire match and leaves a replayable seed", {
    # An auction can clear with certain default. Moncom requires positive survival.
    batch <- antitrust::simulate_markets(2, generator = financial::synthetic_market,
        demand = "logit", conduct = c("auction2nd", "moncom"),
        debt_fraction = 10, seed = 44, max_attempts = 2)
    expect_equal(batch$diagnostics$n_rejected, 2)
    expect_equal(batch$diagnostics$n_generator_errors, 0)
    expect_true(all(vapply(batch$markets, is.null, logical(1))))
    expect_true(all(lengths(batch$diagnostics$attempt_seeds) == 2))
    expect_true(all(grepl("logit::moncom", unlist(batch$diagnostics$rejection_reasons))))
    replay <- financial::synthetic_market("logit", "auction2nd", seed = batch$seeds[1],
        debt_fraction = 10)
    expect_equal(replay@diagnostics$synthetic$seed, batch$seeds[1])
    expect_equal(unname(financial_results(replay)$uncertainty_delta$default_prob_pre), rep(1,4))
    expect_error(financial::synthetic_market(market = replay@diagnostics$synthetic$market,
        seed = 1), "design inputs")
    expect_error(financial::synthetic_market(debtPre = 1:4, debt_fraction = .1), "not both")
    expect_error(financial::synthetic_market("logit", "cournot", conduct = "moncom"), "same")
    expect_error(financial::synthetic_market("ces", parameters = list(alpha = -1)), "gamma")
})

test_that("matched Logit Bertrand quantities include sales in default states", {
    x <- financial::synthetic_market("logit", "bertrand", seed = 51, mktSize = 100,
        debt_fraction = .2, parameters = list(alpha = -.05, shareOutParm = c(2,3)))
    y <- antitrust::simulate(x, ownerPost = c("1","1","3","4"))
    result <- financial_results(y)
    s <- x@diagnostics$synthetic$market$shares
    for (pre in c(TRUE, FALSE)) {
        w <- s * exp(-.05 * (calcPrices(y, pre) - x@parameters$referencePrices))
        scale <- integrate(function(u) dbeta(u, 2, 3)/(sum(w) + u/(1-u)), 0, 1)$value
        expected <- 100 * unname(w) * scale
        expect_equal(if (pre) result$quantities$pre else result$quantities$post, expected)
    }
    expect_equal(antitrust::compare(y, outcomes = "quantity", market = FALSE)$post,
                 result$quantities$post)
})

test_that("a common benchmark moves Logit win rates with per-unit financing", {
    # At identical costs and qualities, participation moves with the
    # common shift in all offers relative to the fixed outside option.
    make <- function(fee) financial::synthetic_market("logit", "auction2nd",
        shares = c(.2,.3,.5), n_firms = 2, reference_margin = .2,
        cost_level = 80, seed = 6, shareOutParm = c(1,1), financingPre = rep(fee, 3))
    q <- function(fee) sum(financial_results(make(fee))$quantities$pre)
    expect_equal(q(20), .5)
    expect_equal(q(0), integrate(function(u) exp(1)/(exp(1) + u/(1-u)), 0, 1)$value)
})
