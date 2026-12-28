test_that("debt market summaries use matching products, markets and costs", {
    # Model rows alternate games. Sorting by game and pre-share first
    # would attach slots labels to table prices and vice versa.
    s <- c(.2, .45, .3, .35, .5, .2)
    p <- 5:10
    owner <- rep(letters[1:3], each = 2)
    model <- debt_fit(prices = p, shares = s, margins = rep(1:2, 3) / (1 - 2 * s / 3) / p,
        ownerPre = owner, ownerPost = ifelse(owner == "b", "a", owner),
        productID = owner, marketID = rep(c("slots", "tables"), 3),
        debtPre = rep(0, 6), mktSize = 1:2, density = "uniform")@model
    invisible(capture.output(report <- summary(model, market = TRUE)))
    invisible(capture.output(revenue <- summary(model, market = TRUE, revenue = TRUE)))
    expect_equal(revenue$paasche, report$paasche)
    expect_setequal(report$marketID, c("slots", "tables"))
    # Direct demand inversion gives the postmerger quantity weights.
    q <- s * exp(rep(c(-1, -.5), 3) * (model@pricePost - p))
    for (game in c("slots", "tables")) {
        i <- model@marketID == game
        r <- report[report$marketID == game, ]
        index <- 100 * (sum(q[i] * model@pricePost[i]) / sum(q[i] * p[i]) - 1)
        expect_equal(r$paasche, index, tolerance = 1e-5)
        expect_equal(r[["Pre-Merger HHI"]], 1e4 * sum(s[i]^2), tolerance = 1e-6)
        expect_equal(r[["HHI Change"]], 2e4 * prod(s[i & owner != "c"]), tolerance = 1e-6)
        revenue_shares <- s[i] * p[i] / sum(s[i] * p[i])
        expect_equal(revenue[["Pre-Merger HHI"]][revenue$marketID == game],
            1e4 * sum(revenue_shares^2), tolerance = 1e-6)
        party <- i & owner != "c"
        profit <- 100 * sum(s[party] * (p[party] - model@mcPre[party]))
        expect_equal(r$leverage, profit, tolerance = 1e-6)
    }
    # Isolate the reporting layer. Split one owner's labels across games
    # and check that only active owners enter each debt concentration.
    model@ownerPre[6] <- model@ownerPost[6] <- "d"
    model@debtPre <- c(1, 0, 2, 0, 3, 4)
    invisible(capture.output(local <- summary(model, market = TRUE)))
    expect_equal(local[["Pre-Merger Debt HHI"]][local$marketID == "slots"], 1e4 * 14/36)
    expect_equal(local[["Pre-Merger Debt HHI"]][local$marketID == "tables"], 1e4 * 21/49)
})

test_that("multiproduct debt summaries count payments once and preserve cost labels", {
    s <- c(.1, .2, .3, .4)
    p <- 6:9
    markup <- 2 / (1 - c(.3, .3, .3, .4) * 7 / 9)
    model <- debt_fit(prices = p, shares = s, margins = c(markup[1] / p[1], NA, NA, NA),
        ownerPre = c("A", "A", "B", "C"), ownerPost = c("A", "A", "A", "C"),
        debtPre = .5 * s * markup, productID = letters[1:4], density = "uniform",
        mcDelta = -(1:4)/100)@model
    invisible(capture.output(rows <- summary(model)))
    expect_equal(rows$mcDelta, -match(rows$Product, letters)/100)
    invisible(capture.output(report <- summary(model, market = TRUE)))
    debt <- c(.3, .3, .4) * markup[-1]
    expect_equal(report[["Pre-Merger Debt HHI"]], 1e4 * sum(debt^2) / sum(debt)^2)
    expect_equal(report[["HHI Debt Change"]], 2e4 * prod(debt[1:2]) / sum(debt)^2)
    expect_equal(report[["HHI Change"]], 1800, tolerance = 1e-5)
    model@ownerPost <- model@ownerPre
    invisible(capture.output(unchanged <- summary(model, market = TRUE)))
    expect_equal(unchanged[["HHI Change"]], 0)
    expect_equal(unchanged[["HHI Debt Change"]], 0)
    expect_true(is.na(unchanged$isProfitable))
})
