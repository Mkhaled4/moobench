##########
# c-scaling.R - section C: scaling with recursion depth, threads, and both (GRID)
#
# usage: Rscript c-scaling.R <all-runs.csv> <output dir>
#   tables: scaling.csv (mean +- CI per size), slopes.csv (linear fits per framework and config)
#   plots:  overhead-vs-size.pdf (DEPTH and THREADS), grid.pdf (heatmaps)
#   absolute energy / time / power per size of one framework: see framework-report.R (scaling.pdf)

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE))
source(file.path(dirname(normalizePath(script_file)), "common.R"))
a <- section_args("c-scaling.R")
runs <- a$runs[a$runs$mode %in% c("DEPTH", "THREADS", "GRID"), ]
if (nrow(runs) == 0) stop("no DEPTH / THREADS / GRID runs")

##########
# Mean +- CI per size, plus overhead vs config 0 at the same size
s <- summarise_runs(runs, c("energy_j", "time_s", "watts", "ns_call", "nj_call"))
o <- compare_configs(runs, "baseline")
s <- merge(s, o[, c(SETTING_KEYS, "config", "energy_j_pct", "ns_call_pct", "watts_pct")],
           by=c(SETTING_KEYS, "config"), all.x=TRUE)
s <- s[order(s$framework, s$mode, s$config, s$threads, s$depth), ]
write_table(s, file.path(a$out, "scaling.csv"))

##########
# Linear fits against size: energy slope / time slope = extra watts per extra second
slope <- function(y, x) if (length(unique(x)) > 1) unname(coef(lm(y ~ x))[2]) else NA
fit_rows <- list()
for (m in c("DEPTH", "THREADS")) {
   x <- if (m == "DEPTH") "depth" else "threads"
   rm <- runs[runs$mode == m, ]
   for (g in split(rm, rm[c("framework", "config")], drop=TRUE)) {
      es <- slope(g$energy_j, g[[x]])
      ts <- slope(g$time_s, g[[x]])
      fit_rows[[length(fit_rows) + 1]] <- data.frame(framework=g$framework[1], mode=m,
         config=g$config[1], label=g$label[1], sizes=length(unique(g[[x]])),
         energy_slope_j = es, time_slope_s = ts, ns_call_slope = slope(g$ns_call, g[[x]]),
         energy_per_time_slope_w = es / ts,
         energy_r2 = if (length(unique(g[[x]])) > 1) summary(lm(g$energy_j ~ g[[x]]))$r.squared else NA)
   }
}
if (length(fit_rows) > 0) write_table(do.call(rbind, fit_rows), file.path(a$out, "slopes.csv"))

##########
# Overhead vs size, one panel per framework: energy % (solid) and time per call % (dashed)
pdf(file.path(a$out, "overhead-vs-size.pdf"), width=11, height=8.5)
for (m in c("DEPTH", "THREADS")) {
   x <- if (m == "DEPTH") "depth" else "threads"
   sm <- s[s$mode == m & s$config != 0, ]
   fws <- sort(unique(sm$framework))
   if (length(fws) == 0) next
   n <- ceiling(sqrt(length(fws)))
   par(mfrow=c(n, ceiling(length(fws) / n)), mar=c(4, 4, 3, 1), oma=c(3, 0, 2, 0))
   for (fw in fws) {
      d <- sm[sm$framework == fw, ]
      configs <- sort(unique(d$config))
      yr <- range(c(d$energy_j_pct, d$ns_call_pct), na.rm=TRUE)
      plot(range(d[[x]]), yr, type="n", log=if (x == "depth") "x" else "", xlab=x,
           ylab="Overhead vs config 0 (%)", main=fw)
      for (i in seq_along(configs)) {
         dc <- d[d$config == configs[i], ]
         dc <- dc[order(dc[[x]]), ]
         lines(dc[[x]], dc$energy_j_pct, type="b", pch=16, col=i)
         lines(dc[[x]], dc$ns_call_pct, type="b", pch=1, lty=2, col=i)
      }
      legend("topleft", legend=unique(d$label[order(d$config)]), col=seq_along(configs), pch=16,
             bty="n", cex=0.6)
   }
   mtext(paste("Overhead vs", x, "- solid = energy, dashed = time per call"), outer=TRUE, cex=1.2)
}
invisible(dev.off())

##########
# GRID: heatmap of energy overhead % over depth x threads, one per framework and config
g <- s[s$mode == "GRID" & s$config != 0, ]
if (nrow(g) > 0) {
   pdf(file.path(a$out, "grid.pdf"), width=11, height=8.5)
   for (fw in sort(unique(g$framework))) {
      gf <- g[g$framework == fw, ]
      configs <- sort(unique(gf$config))
      n <- ceiling(sqrt(length(configs)))
      par(mfrow=c(n, ceiling(length(configs) / n)), mar=c(4, 4, 3, 1), oma=c(0, 0, 2, 0))
      for (cfg in configs) {
         d <- gf[gf$config == cfg, ]
         depths <- sort(unique(d$depth))
         threads <- sort(unique(d$threads))
         z <- matrix(NA, length(depths), length(threads))
         z[cbind(match(d$depth, depths), match(d$threads, threads))] <- d$energy_j_pct
         image(seq_along(depths), seq_along(threads), z, col=hcl.colors(20, "YlOrRd", rev=TRUE),
               axes=FALSE, xlab="depth", ylab="threads", main=d$label[1])
         axis(1, at=seq_along(depths), labels=depths)
         axis(2, at=seq_along(threads), labels=threads)
         text(rep(seq_along(depths), length(threads)), rep(seq_along(threads), each=length(depths)),
              labels=sprintf("%.0f%%", z), cex=0.7)
      }
      mtext(paste(fw, "- GRID, energy overhead vs config 0"), outer=TRUE, cex=1.2)
   }
   invisible(dev.off())
}
message("wrote plots to ", a$out)