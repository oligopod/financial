# Time premerger calibration and the merger counterfactual by number of
# markets. Usage: Rscript tools/bench-debt-equilibria.R [cap_seconds] [out.csv]
args <- commandArgs(trailingOnly = TRUE)
cap <- if (length(args) >= 1) as.numeric(args[1]) else 120
out <- if (length(args) >= 2) args[2] else ""
source("tools/debt-mc-cases.R")
grid <- rbind(
    expand.grid(n = 1, f = c(3, 5), shape = c("1,1", "3,6", "6,3"), rep = 1:2, stringsAsFactors = FALSE),
    expand.grid(n = 2, f = c(3, 5), shape = c("1,1", "6,3"), rep = 1:2, stringsAsFactors = FALSE),
    expand.grid(n = 3:8, f = c(3, 5), shape = "1,1", rep = 1, stringsAsFactors = FALSE))
res <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
    g <- grid[i, ]
    shape <- as.numeric(strsplit(g$shape, ",")[[1]])
    case <- debt_mc_case(1000 + i, g$n, g$f, shape, partial = g$n > 1 && g$rep == 2)
    t0 <- proc.time()[["elapsed"]]
    status <- tryCatch({
        setTimeLimit(elapsed = cap, transient = TRUE)
        sol <- debt_mc_solve(case)
        ok <- all(antitrust::checkEquilibrium(sol$post, tolerance = 1e-6)$status == "pass")
        if (ok) "ok" else "check_failed"
    }, error = function(e) {
        msg <- conditionMessage(e)
        if (grepl("time limit", msg)) "timeout" else paste0("error: ", class(e)[1], ": ", substr(msg, 1, 60))
    }, finally = setTimeLimit(elapsed = Inf))
    r <- data.frame(n = g$n, firms = g$f, shape = g$shape, partial = g$n > 1 && g$rep == 2,
                    seconds = round(proc.time()[["elapsed"]] - t0, 3), status = status)
    print(r, row.names = FALSE); flush.console()
    r
}))
cat("\nSummary (median seconds, ok/total) by markets:\n")
print(do.call(rbind, lapply(split(res, res$n), function(d) data.frame(n = d$n[1],
    median_s = median(d$seconds), ok = sum(d$status == "ok"), total = nrow(d)))), row.names = FALSE)
cat(sprintf("financial %s\n", as.character(utils::packageVersion("financial"))))
if (nzchar(out)) utils::write.csv(res, out, row.names = FALSE)
