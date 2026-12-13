##########
# d-noise.R - section D: how noisy the measurements are
#
# usage: Rscript d-noise.R <all-runs.csv> <output dir>
#   tables: noise.csv (CV and relative CI width per group), gc-noise.csv (GC count in noisy vs calm runs)
#   plots:  noise.pdf (energy per run box plots, CV energy vs CV time)
#   not covered (not in runs.csv): idle power floor; call duration and heap over one run (needs raw-*.csv)

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE))
source(file.path(dirname(normalizePath(script_file)), "common.R"))
a <- section_args("d-noise.R")
runs <- a$runs

##########
# CV and CI width relative to the mean
s <- summarise_runs(runs, c("energy_j", "time_s", "ns_call", "watts"))
noise <- data.frame(s[, c(SETTING_KEYS, "config", "label", "runs")],
   cv_energy = s$energy_j_cv, cv_run_time = s$time_s_cv, cv_ns_call = s$ns_call_cv, cv_power = s$watts_cv,
   ci_rel_energy = s$energy_j_ci95 / s$energy_j_mean, ci_rel_ns_call = s$ns_call_ci95 / s$ns_call_mean)
write_table(noise, file.path(a$out, "noise.csv"))

##########
# Noisy runs: energy more than 1 sd from the group mean. Do they have more GCs or a slower warm-up?
gc_rows <- lapply(split(runs, runs[c(SETTING_KEYS, "config")], drop=TRUE), function(g) {
   if (nrow(g) < 4 || all(is.na(g$energy_j))) return(NULL)
   z <- abs(g$energy_j - mean(g$energy_j, na.rm=TRUE)) / sd(g$energy_j, na.rm=TRUE)
   noisy <- !is.na(z) & z > 1
   data.frame(g[1, c(SETTING_KEYS, "config", "label")], noisy_runs = sum(noisy),
      gc_noisy = mean(g$gc_count[noisy]), gc_calm = mean(g$gc_count[!noisy]),
      warmup_ratio_noisy = mean(g$warmup_ratio[noisy]), warmup_ratio_calm = mean(g$warmup_ratio[!noisy]),
      spearman_gc_energy = suppressWarnings(cor(g$gc_count, g$energy_j, method="spearman")))
})
write_table(do.call(rbind, gc_rows), file.path(a$out, "gc-noise.csv"))

##########
# Plots: one page per setting
pdf(file.path(a$out, "noise.pdf"), width=11, height=8.5)
for (i in seq_len(nrow(settings_of(runs)))) {
   st <- settings_of(runs)[i, ]
   r <- in_setting(runs, st)
   n <- in_setting(noise, st)
   par(mfrow=c(2, 1), mar=c(2, 5, 3, 1), oma=c(12, 0, 2, 0))
   if (all(is.na(r$energy_j))) {
      plot.new(); title(main="Energy per run (no data)")
   } else {
      grp <- paste(r$framework, r$label, sep=": ")
      ord <- unique(grp[order(r$framework, r$config)])
      # relative to the group mean, so frameworks with very different energy fit on one axis
      rel <- r$energy_j / ave(r$energy_j, grp, FUN=function(v) mean(v, na.rm=TRUE))
      boxplot(rel ~ factor(grp, levels=ord), xaxt="n", xlab="", ylab="Energy / group mean",
              main="Spread of energy per run")
      abline(h=1, lty=2, col="grey50")
   }
   par(mar=c(1, 5, 3, 1))
   names <- paste(n$framework, n$label, sep=": ")
   cv <- 100 * rbind(n$cv_energy, n$cv_ns_call)
   barplot(cv, beside=TRUE, ylim=c(0, 1.3 * max(cv, 0.1, na.rm=TRUE)), names.arg=names, las=2, cex.names=0.7,
           col=c("darkorange", "steelblue"), ylab="CV (%)", main="CV of energy vs CV of time per call",
           legend.text=c("energy", "time per call"), args.legend=list(x="topleft", bty="n"))
   mtext(st$setting, outer=TRUE, cex=1.2)
}
invisible(dev.off())
message("wrote noise.pdf")