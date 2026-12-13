##########
# e-explain.R - section E: why the energy differs (energy = average power x run time)
#
# usage: Rscript e-explain.R <all-runs.csv> <output dir>
#   tables: e1-time.csv (GC, heap, ns/call overhead), split.csv (extra energy = longer runs + higher power),
#           regression.csv (energy ~ run time + GC + heap)
#   plots:  explain.pdf (GC count vs run time, stacked split of the extra energy)
#   E2 (CPU time, threads, perf counters) needs data that runs.csv does not have yet

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE))
source(file.path(dirname(normalizePath(script_file)), "common.R"))
a <- section_args("e-explain.R")
runs <- a$runs[!is.na(a$runs$energy_j), ]
if (nrow(runs) == 0) stop("no runs with energy data")

##########
# E1: time differences - GC, heap and per-call cost vs config 0
e1 <- compare_configs(runs, "baseline", c("ns_call", "gc_count", "heap_max_mb"))
write_table(e1, file.path(a$out, "e1-time.csv"))

##########
# Split of the extra energy vs config 0:
#   E1 - E0 = P0 * (t1 - t0)  +  t1 * (P1 - P0)
#             longer runs        higher power
s <- summarise_runs(runs, c("energy_j", "time_s", "watts"))
split_rows <- list()
for (g in split(s, s[SETTING_KEYS], drop=TRUE)) {
   b <- g[g$config == 0, ]
   if (nrow(b) == 0 || is.na(b$energy_j_mean)) next
   g <- g[g$config != 0, ]
   time_part  <- b$watts_mean * (g$time_s_mean - b$time_s_mean)
   power_part <- g$time_s_mean * (g$watts_mean - b$watts_mean)
   extra <- g$energy_j_mean - b$energy_j_mean
   split_rows[[length(split_rows) + 1]] <- data.frame(g[, c(SETTING_KEYS, "config", "label")],
      extra_energy_j = extra, from_longer_runs_j = time_part, from_higher_power_j = power_part,
      longer_runs_share = time_part / (time_part + power_part),
      energy_pct = 100 * extra / b$energy_j_mean)
}
sp <- do.call(rbind, split_rows)
write_table(sp, file.path(a$out, "split.csv"))

##########
# E3 (partial): regression of energy on run time, GC and heap, per framework and setting
reg_rows <- lapply(split(runs, runs[SETTING_KEYS], drop=TRUE), function(g) {
   g <- g[!is.na(g$energy_j), ]
   if (nrow(g) < 6) return(NULL)
   f <- lm(energy_j ~ time_s + gc_count + heap_max_mb, data=g)
   co <- coef(f)
   data.frame(g[1, SETTING_KEYS], runs=nrow(g), intercept=co[1], per_second=co["time_s"],
      per_gc=co["gc_count"], per_heap_mb=co["heap_max_mb"], r2=summary(f)$r.squared, row.names=NULL)
})
write_table(do.call(rbind, reg_rows), file.path(a$out, "regression.csv"))

##########
# Plots: one page per setting
cols <- framework_colours(runs$framework)
pdf(file.path(a$out, "explain.pdf"), width=11, height=8.5)
for (i in seq_len(nrow(settings_of(runs)))) {
   st <- settings_of(runs)[i, ]
   r <- in_setting(runs, st)
   par(mfrow=c(1, 2), mar=c(14, 5, 3, 1), oma=c(0, 0, 2, 0))
   plot(r$gc_count, r$time_s, pch=16, col=cols[r$framework], xlab="GC count (measurement phase)",
        ylab=METRICS[["time_s"]], main="GC count vs run time")
   legend("topleft", legend=names(cols), col=cols, pch=16, bty="n", cex=0.7)
   p <- if (is.null(sp)) NULL else in_setting(sp, st)
   if (is.null(p) || nrow(p) == 0) {
      plot.new(); title(main="Extra energy split (no energy data)")
   } else {
      barplot(rbind(p$from_longer_runs_j, p$from_higher_power_j), names.arg=paste(p$framework, p$label, sep=": "),
              las=2, cex.names=0.7, col=c("steelblue", "darkorange"), ylab="Extra energy vs config 0 (J)",
              main="Extra energy = longer runs + higher power",
              legend.text=c("longer runs", "higher power"), args.legend=list(x="topleft", bty="n"))
   }
   mtext(st$setting, outer=TRUE, cex=1.2)
}
invisible(dev.off())
message("wrote explain.pdf")