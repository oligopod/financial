.debt_endpoint <- function(object,pre) {
    if (pre && !is.null(object@diagnostics$before)) object@diagnostics$before else object@model
}

.debt_outcome <- function(object, pre) {
    m <- .debt_endpoint(object,pre)
    p <- if (pre) m@pricePre else m@pricePost
    q <- .debt_units(m,pre)
    data.frame(product=m@productID,market=m@marketID,label=m@labels,
               owner=if (pre) m@ownerPre else m@ownerPost,price=p,quantity=q,
               profit=(p-calcMC(m,pre))*q,margin=calcMargins(m,pre),row.names=NULL)
}

.debt_join <- function(a,b) {
    keys <- c("product","market")
    z <- unique(rbind(a[keys],b[keys]))
    lookup <- function(x) {
        k <- merge(z,x,by=keys,all.x=TRUE,sort=FALSE)
        # Match pairs by integer codes, including IDs with punctuation.
        code <- function(y) paste(match(y$product,z$product),match(y$market,z$market))
        k[match(code(z),code(k)),,drop=FALSE]
    }
    list(pre=lookup(a),post=lookup(b))
}

.debt_results <- function(object) {
    y <- .debt_join(.debt_outcome(object,TRUE),.debt_outcome(object,FALSE))
    table <- function(key) data.frame(product=y$pre$product,market=y$pre$market,
                                     pre=y$pre[[key]],post=y$post[[key]])
    q <- table("quantity")
    q$pre[is.na(q$pre)] <- 0
    q$post[is.na(q$post)] <- 0
    list(prices=table("price"),quantities=q,uncertainty_delta=object@diagnostics$uncertainty_delta)
}

.debt_total <- function(value,m,market) {
    if (!market) return(stats::setNames(as.numeric(value),m@labels))
    ans <- rowsum(value,m@marketID,reorder=FALSE)
    if (length(ans)==1L) return(as.numeric(ans))
    stats::setNames(c(ans),rownames(ans))
}

setMethod("calcQuantities","DebtFit",function(object,pre=TRUE,market=FALSE) {
    m <- .debt_endpoint(object,pre)
    .debt_total(.debt_units(m,pre),m,market)
})
setMethod("calcRevenues","DebtFit",function(object,pre=TRUE,market=FALSE) {
    m <- .debt_endpoint(object,pre)
    .debt_total(.debt_units(m,pre)*if (pre) m@pricePre else m@pricePost,m,market)
})
setMethod("calcProducerSurplus","DebtFit",function(object,pre=TRUE) {
    m <- .debt_endpoint(object,pre)
    .debt_total(.debt_outcome(object,pre)$profit,m,FALSE)
})
setMethod("calcPriceDelta","DebtFit",function(object,levels=FALSE,market=FALSE,party=FALSE,
        isMax=FALSE,index=c("paasche","laspeyres"),...) {
    if (isMax || length(list(...))) stop("Unsupported debt price options.")
    index <- match.arg(index)
    pair <- .debt_join(.debt_outcome(object,TRUE),.debt_outcome(object,FALSE))
    a <- pair$pre
    b <- pair$post
    delta <- function(x,y) if (levels) y-x else y/x-1
    if (!market && !party) return(stats::setNames(delta(a$price,b$price),
        ifelse(is.na(a$label),b$label,a$label)))
    keep <- is.finite(a$price) & is.finite(b$price)
    if (party) keep <- keep & b$owner %in% b$owner[which(keep & a$owner != b$owner)]
    weight <- if (index=="paasche") b$quantity else a$quantity
    vapply(unique(a$market),function(k) {
        i <- keep & a$market == k
        if (!any(i)) return(NA_real_)
        delta(weighted.mean(a$price[i],weight[i]),weighted.mean(b$price[i],weight[i]))
    },numeric(1))
})

setMethod("hhi","DebtFit",function(object,pre=TRUE,revenue=FALSE,insideonly=TRUE) {
    m <- .debt_snapshot(object,pre)
    if (!insideonly && revenue != (m@demand == "ces"))
        stop("Outside shares require units in Logit or revenue in CES.")
    q <- if (revenue) calcRevenues(object,pre) else calcQuantities(object,pre)
    vapply(seq_along(m@mktSize),function(j) {
        i <- m@marketID == unique(m@marketID)[j]
        base <- if (insideonly) sum(q[i]) else m@mktSize[j]
        sum((100*rowsum(q[i],m@ownerPre[i],reorder=FALSE)/base)^2)
    },numeric(1))
})

# Log of the full demand index relative to the original inside benchmark.
# The same draw y is used on both sides of every comparison.
.debt_index_fun <- function(m) {
    auction <- m@conduct == "auction2nd"
    p <- if (auction) calcMC(m) else m@pricePre
    ix <- .market_index(m,p)
    shift <- ix$logB-m@slopes$logOutside
    if (m@conduct == "cournot") {
        Y <- 1-.market_state(m,TRUE,p)$outside[1L]
        if (m@demand=="logit") return(function(y) y-log1p(-Y))
        return(function(y) y-.ces_inside(y-shift,m@slopes$gamma,log(Y),TRUE))
    }
    if (auction && m@demand=="ces") {
        S <- c(rowsum(ix$s,m@ownerPre,reorder=FALSE))
        return(function(y) .ces_auction_draw(y-shift,S,m@slopes$gamma)$logIndex+shift)
    }
    function(y) {
        x <- outer(y,shift,"-")
        y-stats::plogis(x,log.p=TRUE)
    }
}

setMethod("CV","DebtFit",function(object,...) {
    if (length(list(...))) stop("Use exit or entry in a debt counterfactual.")
    m <- .debt_snapshot(object)
    n <- .debt_snapshot(object,FALSE)
    before <- .debt_index_fun(m)
    after <- .debt_index_fun(n)
    ces <- m@demand=="ces"
    if (ces && m@conduct=="auction2nd" && length(unique(m@ownerPre))>1L &&
        length(unique(n@ownerPre))==1L) {
        # At a monopoly the full index is O(sqrt(U)). Move the singular
        # factor U^(-r) from the expenditure ratio into the Beta density.
        r <- .5/(m@slopes$gamma-1)
        a <- m@shareOutParm[1]
        b <- m@shareOutParm[2]
        if (a <= r) return(stats::setNames(Inf,unique(m@marketID)))
        ratio <- .market_integral(c(a-r,b),function(y) {
            exp((after(y)-before(y))/(1-m@slopes$gamma)+r*stats::plogis(y,log.p=TRUE))
        })
        cv <- m@mktSize*expm1(log(ratio)+lbeta(a-r,b)-lbeta(a,b))
        return(stats::setNames(cv,unique(m@marketID)))
    }
    change <- .market_integral(m@shareOutParm,function(y) {
        delta <- matrix(after(y)-before(y),nrow=length(y))
        if (ces) expm1(sweep(delta,2,1-m@slopes$gamma,"/")) else
            sweep(delta,2,m@slopes$alpha,"/")
    })
    cv <- m@mktSize*change
    if (m@conduct=="auction2nd" && !ces)
        cv <- cv+sum(calcProducerSurplus(object,FALSE))-sum(calcProducerSurplus(object))
    stats::setNames(as.numeric(cv),unique(m@marketID))
})

# Derivative of expected units with respect to state prices. Logit uses
# additive shifts scaled by mean price (bid in auctions). CES uses proportional
# shifts of each price schedule, including state-contingent auction payments.
setMethod("elast","DebtFit",function(object,pre=TRUE,market=FALSE) {
    m <- .debt_snapshot(object,pre)
    auction <- m@conduct=="auction2nd"
    ces <- m@demand=="ces"
    p <- if (auction) calcMC(m) else m@pricePre
    ix <- .market_index(m,p)
    shift <- ix$logB-m@slopes$logOutside
    n <- length(p)
    ans <- matrix(0,n,n,dimnames=list(m@labels,m@labels))
    q <- calcQuantities(object,pre)
    qty <- m@conduct=="cournot"
    if (qty) Y <- 1-.market_state(m,TRUE,p)$outside[1L]
    if (auction && ces) {
        S <- c(rowsum(ix$s,m@ownerPre,reorder=FALSE))
        f <- match(m@ownerPre,unique(m@ownerPre))
        moment <- .market_integral(m@shareOutParm,function(y) {
            draw <- .ces_auction_draw(y-shift,S,m@slopes$gamma)
            share <- sweep(draw$share[,f,drop=FALSE],2,ix$s/S[f],"*")
            units <- m@mktSize*sweep(share*draw$discount[,f,drop=FALSE],2,p,"/")
            do.call(cbind,lapply(seq_len(n),function(j) units*share[,j]))
        },shift=shift)
        ans[] <- (m@slopes$gamma-1)*matrix(moment,n,n)/q
        diag(ans) <- diag(ans)-m@slopes$gamma
    } else for (k in seq_along(m@mktSize)) {
        i <- which(m@marketID==unique(m@marketID)[k])
        if (qty) r <- Y else {
            mt <- .debt_survival_moments(1,0,m@shareOutParm,log_ratio=shift[k])
            r <- 1-mt$h/mt$g
        }
        id <- diag(length(i))
        share <- matrix(ix$s[i]*r,length(i),length(i),byrow=TRUE)
        ans[i,i] <- if (ces) (m@slopes$gamma[k]-1)*share-m@slopes$gamma[k]*id else
            sweep(id-share,2,m@slopes$alpha[k]*p[i],"*")
    }
    if (!market) return(ans)
    .debt_total(q*rowSums(ans),m,TRUE)/.debt_total(q,m,TRUE)
})

setMethod("diversion","DebtFit",function(object,pre=TRUE,revenue=FALSE) {
    e <- elast(object,pre)
    volume <- if (revenue) calcRevenues(object,pre) else calcQuantities(object,pre)
    if (any(diag(e)==0)) stop("Diversion requires nonzero own responses.")
    -t(e)/diag(e)*tcrossprod(1/volume,volume)
})
