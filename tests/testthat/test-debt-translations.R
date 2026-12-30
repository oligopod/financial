test_that("both conversion modes cover all directed pairs of debt games", {
    fits <- financial::synthetic_market("all","all",seed=71)
    extended <- Sys.getenv("FINANCIAL_EXTENDED_TESTS") == "1"
    for (i in seq_along(fits)) {
        f <- fits[[i]]
        # Cycle through both demand systems and every conduct in the fast suite.
        targets <- if (extended) setdiff(seq_along(fits),i) else (i+6) %% 10 + 1
        for (j in targets) for (mode in c("baseline","costs")) {
            t <- fits[[j]]
            spec <- function(x) financial::model_spec("debt", x@spec$demand, x@spec$conduct)
            plan <- financial::model_transition(spec(f),spec(t),preserve=mode)
            a <- list(object=f,demand=t@spec$demand,conduct=t@spec$conduct,preserve=mode)
            for (key in plan$required_arguments)
                a[[key]] <- if (key=="bargpowerPre") t@model@power else coef(t)[[key]]
            x <- do.call(antitrust::respecify,a)
            expect_identical(x@spec,t@spec)
            expect_identical(x@model@ownerPre,f@model@ownerPre)
            expect_identical(x@model@debtPre,f@model@debtPre)
            expect_equal(x@model@shareOutParm,f@model@shareOutParm)
            expect_true(all(antitrust::checkEquilibrium(x)$status=="pass"))
            if (mode=="baseline") {
                expect_equal(calcPrices(x),calcPrices(f),ignore_attr=TRUE)
                expect_equal(calcQuantities(x),calcQuantities(f),tolerance=1e-7)
                expect_equal(calcRevenues(x),calcRevenues(f),tolerance=1e-7)
            } else expect_equal(x@model@mcPre,f@model@mcPre)
        }
    }
})

test_that("converting demand at common prices preserves units at each outside draw", {
    f <- financial::synthetic_market(seed=71)
    p <- calcPrices(f) * c(.95,.92,1.03,1)
    x <- respecify(f,demand="ces",gamma=5,at=rev(p))
    expect_equal(calcPrices(x),calcPrices(respecify(f,demand="ces",gamma=5,at=p)))
    expect_error(respecify(f,demand="ces",gamma=5,at=p[-1]),"at")
    u <- coef(f)
    v <- coef(x)
    w <- exp(u$meanval+u$alpha*p)
    ref <- sum(exp(u$meanval+u$alpha*u$referencePrices))
    b <- v$meanval*p^(1-v$gamma)
    for (odds in c(.01,.3,1,4,100)) {
        units <- f@model@mktSize*w/(sum(w)+ref*odds)
        spending <- x@model@mktSize*b/(sum(b)+exp(v$logOutside)*odds)
        expect_equal(unname(spending/p),unname(units),tolerance=1e-10)
    }
    back <- respecify(x,demand="logit",alpha=u$alpha,at=p)
    expect_equal(calcPrices(back),calcPrices(f),tolerance=1e-6,ignore_attr=TRUE)
    expect_equal(calcQuantities(back),calcQuantities(f),tolerance=1e-6)
    expect_equal(back@model@mktSize,f@model@mktSize)
})

test_that("baseline inversion preserves units, distinguishes bids, and supports new proposals", {
    f <- financial::synthetic_market("logit","moncom",seed=71,n_firms=2,n_products=c(2,1),
                                     cost_rule="uniform")
    x <- respecify(f,demand="ces",conduct="auction2nd",gamma=5,preserve="baseline",
                   financingPre=c("2"=.25))
    expect_equal(x@model@financingPre,c(0,.25,0,0))
    expect_equal(calcQuantities(x),calcQuantities(f),tolerance=1e-7)
    expect_equal(sum(calcQuantities(f))/f@model@mktSize,sum(calcRevenues(x))/x@model@mktSize)
    expect_equal(unname(calcMC(x)),unname(x@model@mcPre+x@model@financingPre))
    plain <- respecify(f,demand="ces",conduct="auction2nd",gamma=5,preserve="baseline")
    expect_equal(calcMC(x),calcMC(plain))
    expect_equal(x@model@mcPre[2],plain@model@mcPre[2]-.25)
    back <- respecify(x,demand="logit",conduct="moncom",alpha=coef(f)$alpha,preserve="baseline")
    expect_equal(unname(calcMC(back)),unname(calcPrices(f)+1/coef(f)$alpha))
    expect_equal(calcQuantities(back),calcQuantities(f),tolerance=1e-7)
    e <- antitrust::entrant("X",coef(x)$meanval[1],calcMC(x)[1],debt=.01)
    path <- simulate(x,antitrust::add_step(antitrust::counterfactual(entry=e),exit="X"))
    expect_equal(calcQuantities(antitrust::final_result(path),FALSE),calcQuantities(x),tolerance=1e-6)
    expect_true(all(is.finite(CV(path))))
})

test_that("multiple markets keep their own slopes, outside law and pooled firm debt", {
    f <- antitrust::specify_model(financial::model_spec("debt","ces","moncom"),
        parameters=list(meanval=c(1,2,3,4),gamma=c(4,5),shareOutParm=c(3,4)),
        prices=rep(5,4),mcPre=c(3,3.5,4,4.2),ownerPre=c("B","B","A","A"),
        productID=c("b","b","a","a"),marketID=c("y","x","y","x"),
        debtPre=c(.01,0,.02,0),mktSize=c(y=30,x=20))
    for (mode in c("costs","baseline")) {
        p <- if (mode=="costs") calcPrices(f) else NULL
        x <- respecify(f,demand="logit",conduct="bertrand",alpha=c(y=-1.4,x=-1.2),
                       preserve=mode,at=p)
        expect_equal(coef(x)$alpha,c(-1.2,-1.4))
        expect_equal(x@model@debtPre,f@model@debtPre)
        if (mode=="baseline") expect_equal(calcQuantities(x),calcQuantities(f))
        back <- respecify(x,demand="ces",conduct="moncom",gamma=coef(f)$gamma,
                          preserve=mode,at=p)
        expect_equal(calcQuantities(back),calcQuantities(f),tolerance=1e-6)
        expect_equal(calcMC(back),calcMC(f),tolerance=1e-6)
        expect_error(respecify(f,conduct="cournot",preserve=mode),"single market")
    }
})

test_that("invalid or underidentified conversions fail explicitly", {
    f <- financial::synthetic_market(seed=71)
    expect_error(respecify(f,demand="ces"),"gamma")
    expect_error(respecify(f,demand="ces",gamma=4,mktSize=10),"both")
    expect_error(respecify(f,preserve="baseline",mcPre=1:4),"Baseline conversion")
    expect_error(respecify(f,conduct="bargaining",preserve="baseline"),"bargpowerPre")
    expect_error(respecify(f,conduct="bargaining",preserve="baseline",bargpowerPre=c("2"=.3)),
                 "bargpowerPre")
    expect_error(respecify(f,conduct="auction2nd",preserve="baseline",
                           financingPre=rep(200,4)),"admissible")
    expect_error(financial::model_transition(financial::model_spec("bank"),
                 financial::model_spec("debt")),"Bank")
    from <- antitrust::model_spec("logit","bertrand")
    to <- antitrust::model_spec("logit","cournot")
    expect_identical(financial::model_transition(from,to),antitrust::model_transition(from,to))
})

test_that("an infeasible baseline is rejected without changing the requested slope", {
    x <- financial::synthetic_market("ces","auction2nd",seed=71,n_firms=2,n_products=c(2,1),
                                    cost_rule="uniform",financingPre=1:4/10)
    convert <- function(a) respecify(x,demand="logit",conduct="cournot",alpha=a,preserve="baseline")
    expect_error(convert(-.033),"admissible")
    y <- convert(-.05)
    expect_true(all(calcMC(y)>=0))
    expect_equal(coef(y)$alpha,-.05)
    expect_equal(calcQuantities(y),calcQuantities(x),tolerance=1e-7)
    z <- respecify(x,demand="logit",conduct="moncom",alpha=-.05,mcPre=c("2"=20),
                   ownerPre=c("1"="A"),debtPre=c("2"=.1))
    expect_length(intersect(c("mcPre","ownerPre","debtPre"),z@diagnostics$transition$retain),0)
})
