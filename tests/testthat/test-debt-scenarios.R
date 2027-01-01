test_that("all ten games admit entry, changes in ownership and quality, exit and path resume", {
    fits <- financial::synthetic_market("all","all",seed=71)
    expect_true(all(subset(financial::supportedModels(),family=="debt")$path))
    for (fit in fits) {
        v <- coef(fit)$meanval
        ces <- fit@spec$demand=="ces"
        auction <- fit@spec$conduct=="auction2nd"
        entry <- antitrust::entrant("E",v[2],calcMC(fit)[2],debt=.01)
        step <- antitrust::counterfactual(entry=entry,ownership=c("2"="1"),
            quality=c("3"=.1),costs=c("1"=-.05),exit="4")
        x <- simulate(fit,step)
        expect_equal(unname(calcPrices(x)),unname(calcPrices(fit)),tolerance=1e-6)
        expect_identical(x@model@ownerPost,c("1","1","3","E"))
        expect_equal(x@model@debtPost[4],.01)
        expect_equal(unname(calcMC(x,FALSE)[1]), unname(if (!ces && auction)
            calcMC(fit)[1]-.05 else .95*calcMC(fit)[1]))
        expect_equal(coef(x)$meanval[3],if (ces) 1.1*v[3] else v[3]+log1p(.1))
        expect_true(all(checkEquilibrium(x)$status=="pass"))
        result <- financial_results(x)
        expect_equal(result$prices$product,c("1","2","3","4","E"))
        expect_true(is.na(result$prices$post[4]) && is.na(result$prices$pre[5]))
        expect_equal(result$quantities$post[4],0)
        expect_equal(result$quantities$pre[5],0)
        expect_true(all(is.na(calcPriceDelta(x)[4:5])))
        expect_equal(as.numeric(calcRevenues(x,FALSE)),unname(calcPrices(x,FALSE)*calcQuantities(x,FALSE)))
        expect_equal(unname(diag(diversion(x,FALSE))),rep(-1,4))
        expect_true(all(is.finite(elast(x,FALSE))))
        expect_true(is.finite(hhi(x,FALSE)))
        expect_true(is.finite(CV(x)))
        cmp <- antitrust::compare(x,market=FALSE,outcomes="price")
        expect_equal(sum(!cmp$active_pre),1)
        expect_equal(sum(!cmp$active_post),1)
        cf <- antitrust::add_step(step,costs=c(E=-.03))
        path <- simulate(fit,cf)
        expect_true(antitrust::transition_ok(path))
        expect_true(all(check_debt_transition(path)$status == "pass"))
        restored <- antitrust::market_at(path, 1)
        expect_equal(calcPrices(restored), calcPrices(x, FALSE))
        expect_equal(calcQuantities(restored), calcQuantities(x, FALSE))
        resumed <- simulate(path,antitrust::counterfactual(exit="E"))
        direct <- simulate(fit,antitrust::add_step(cf,exit="E"))
        expect_equal(calcPrices(resumed),calcPrices(direct))
        expect_identical(as.numeric(is.na(calcPrices(resumed)["E",])),c(1,0,0,1))
        expect_equal(unname(CV(path)[1]),unname(CV(x)))
    }
})

test_that("fixed outside mass survives entry, exit, respecification and quality changes", {
    for (d in c("logit","ces")) {
        ces <- d=="ces"
        f <- financial::synthetic_market(d,"moncom",seed=4,n_firms=2)
        q <- calcQuantities(f)
        s <- simulate(f,antitrust::counterfactual(quality=c("1"=.2)))
        p <- calcPrices(f)
        pars <- coef(f)
        w <- if (ces) pars$meanval*p^(1-pars$gamma) else exp(pars$meanval+pars$alpha*p)
        ref <- pars$referencePrices
        B <- sum(if (ces) pars$meanval*ref^(1-pars$gamma) else exp(pars$meanval+pars$alpha*ref))
        M <- f@model@mktSize
        avg <- function(fun) integrate(function(u) dbeta(u,4,6)*fun(B*u/(1-u)),0,1)$value
        ratio <- function(z) 1+.2*w[1]/(z+sum(w))
        expected <- M*avg(function(z) if (ces) ratio(z)^(1/(1-pars$gamma))-1 else
            log(ratio(z))/pars$alpha)
        expect_equal(unname(CV(s)),unname(expected),tolerance=1e-7)
        expect_lt(CV(s)[1],0)
        expect_equal(unname(calcQuantities(s,FALSE)[2]),unname(M*avg(function(z)
            w[2]/(z+sum(w)+.2*w[1]))/if (ces) p[2] else 1))
        e <- antitrust::entrant("E",pars$meanval[1],calcMC(f)[1])
        path <- simulate(f,antitrust::add_step(antitrust::counterfactual(entry=e),exit="E"))
        expect_equal(unname(calcQuantities(antitrust::final_result(path),FALSE)),unname(q),tolerance=1e-6)
        expect_lt(CV(path)[1],0)
        expect_gt(CV(path)[2],0)
        g <- respecify(f,meanval=coef(s)$meanval)
        expect_equal(unname(calcQuantities(g)),unname(calcQuantities(s,FALSE)))
        expect_equal(unname(calcPrices(update(f,mcPre=1.01*calcMC(f)))),
                     unname(calcPrices(simulate(f,mcDelta=rep(.01,3)),FALSE)))
        expect_true(all(checkEquilibrium(respecify(f,conduct="bertrand"))$status=="pass"))
    }
    expect_s4_class(respecify(financial::synthetic_market(seed=51,n_firms=2),
        demand="ces",gamma=4,mktSize=1e4,meanval=rep(1,3)),"DebtFit")
})

test_that("remaining products retain debt and multi-market rows stay aligned", {
    fit <- antitrust::specify_model(financial::model_spec("debt","ces","moncom"),
        parameters=list(meanval=rep(1,6),gamma=c(4,5),shareOutParm=c(2,3)),
        prices=rep(6,6),ownerPre=rep(c("A","A","B"),each=2),mcPre=rep(3,6),
        debtPre=rep(.01,6),productID=rep(letters[1:3],each=2),
        marketID=rep(c("x","y"),3),mktSize=c(20,30))
    expect_equal(calcPrices(respecify(fit,gamma=c(y=5,x=4))),calcPrices(fit))
    x <- simulate(fit,antitrust::counterfactual(exit="a",entry=antitrust::entrant("D",1,3,debt=.03)))
    expect_equal(sum(x@model@debtPost[x@model@ownerPost=="A"]),.04)
    expect_equal(sum(x@model@debtPost[x@model@ownerPost=="D"]),.03)
    expect_equal(nrow(financial_results(x)$prices),8)
    expect_equal(length(CV(x)),2)
    expect_equal(unname(CV(x)),c(0,0),tolerance=1e-8)
    expect_equal(elast(x,FALSE)[1,2],0)
    expect_error(simulate(fit,antitrust::counterfactual(exit=1)),"every market")
    expect_error(simulate(fit,antitrust::counterfactual(exit="missing")),"Unknown")
    expect_error(simulate(fit,antitrust::counterfactual(tariff=1)),"Unsupported")
    expect_error(simulate(fit,antitrust::counterfactual(entry=antitrust::entrant("X",-1,2))),"meanval")
})

test_that("large cost increases preserve feasible Logit starts and bid costs are additive", {
    spec <- function(conduct) antitrust::specify_model(financial::model_spec("debt","logit",conduct),
        parameters=list(alpha=-1,meanval=c(0,.1,.2),shareOutParm=c(2,3)),
        prices=rep(5,3),mcPre=rep(3,3),debtPre=rep(.01,3),productID=letters[1:3],
        ownerPre=LETTERS[1:3],mktSize=10)
    fit <- spec("bertrand")
    z <- simulate(fit,antitrust::counterfactual(costs=c(b=.5)))
    expect_true(all(checkEquilibrium(z)$status=="pass"))
    expect_equal(unname(calcPrices(z,FALSE)),c(4.330377,5.584922,4.396479),tolerance=2e-6)
    y <- simulate(spec("auction2nd"),mcDelta=c(b=.5),financingPost=c(.1,.2,.3))
    expect_equal(unname(calcMC(y,FALSE)),c(3.1,3.7,3.3))
    expect_equal(unname(calcMC(y)),rep(3,3))
})

test_that("a calibrated update uses the recorded observations", {
    spec <- financial::model_spec("debt","ces","moncom")
    x <- antitrust::calibrate_model(spec,prices=c(4,5),shares=c(.5,.5),
        margins=c(.25,.25),ownerPre=c("A","B"),shareOutParm=c(2,3))
    expect_equal(coef(update(x,margins=c(.2,.2)))$gamma,5)
    expect_equal(coef(eval(update(x,margins=c(.2,.2),evaluate=FALSE)))$gamma,5)
    expect_error(update(x,conduct="bertrand"),"respecify")
})


test_that("Logit pricing shares survive transfer to the path solver", {
    f <- financial::synthetic_market("logit","bertrand",seed=51,n_firms=2)
    z <- simulate(f,antitrust::counterfactual(quality=c("2"=0)))
    for (pre in c(TRUE,FALSE)) {
        expect_equal(calcShares(z,pre),calcShares(f),tolerance=1e-7)
        expect_equal(calcShares(z,pre,revenue=TRUE),calcShares(f,revenue=TRUE),tolerance=1e-7)
        expect_equal(calcQuantities(z,pre),calcQuantities(f),tolerance=1e-7)
    }
})

test_that("CES auction compensation detects an infinite mean and resolves the finite tail", {
    # With equal products, the full pre-merger price index in cost units
    # satisfies B^2-(Z+1/2)B-Z/2=0. Monopoly gives B^2-ZB-Z=0.
    make <- function(gamma) {
        fit <- antitrust::specify_model(financial::model_spec("debt","ces","auction2nd"),
            parameters=list(gamma=gamma,meanval=c(1,1),shareOutParm=c(1,1)),
            prices=rep(5,2),mcPre=rep(3,2),debtPre=rep(.05,2),
            productID=c("a","b"),ownerPre=c("A","B"),mktSize=10)
        simulate(fit,antitrust::counterfactual(ownership=c(b="A")))
    }
    expect_true(is.infinite(CV(make(1.5))))
    expect_equal(unname(CV(make(1.51))),185.56335876,tolerance=1e-7)
    expect_equal(unname(CV(make(1.6))),20.291883277,tolerance=1e-7)
})

test_that("retiring a product cannot give its ID to a new firm", {
    f <- financial::synthetic_market(seed=51)
    expect_error(simulate(f,antitrust::counterfactual(exit="2",
        entry=antitrust::entrant("2",0,75))),"new product")
    expect_equal(calcShares(simulate(f,antitrust::counterfactual(exit="2")),insideOnly=TRUE,
        revenue=TRUE),calcShares(f,insideOnly=TRUE,revenue=TRUE))
})

test_that("explicit outside anchors reproduce the post-entry market from coefficients", {
    for (d in c("logit","ces")) {
        f <- financial::synthetic_market(d,"bertrand",seed=51)
        e <- antitrust::entrant("X",coef(f)$meanval[2],calcMC(f)[2])
        s <- simulate(f,antitrust::counterfactual(entry=e))
        m <- s@model
        again <- antitrust::specify_model(financial::model_spec("debt",d,"bertrand"),
            parameters=coef(s),ownerPre=m@ownerPost,mcPre=m@mcPost,debtPre=m@debtPost,
            productID=m@productID,prices=m@pricePost,mktSize=m@mktSize)
        expect_equal(unname(calcPrices(again)),unname(calcPrices(s,FALSE)),tolerance=1e-6)
        expect_equal(unname(calcQuantities(again)),unname(calcQuantities(s,FALSE)),tolerance=1e-6)
    }
})
