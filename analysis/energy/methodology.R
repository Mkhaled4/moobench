##########
# methodology.R - tables for the methodology chapter
#
# usage: Rscript methodology.R <all-runs.csv> <output dir> [frameworks dir]
#   tables: settings.csv (experiments per framework and setting), ci-widths.csv,
#           machine.txt (configuration.txt files found below [frameworks dir], if given)
#   plots:  ci-vs-runs.pdf (relative CI width with the first k runs: are 10 runs enough?)
#   not covered: idle power (not measured yet)

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE))
source(file.path(dirname(normalizePath(script_file)), "common.R"))
a <- section_args("methodology.R")
runs <- a$runs
args <- commandArgs(trailingOnly=TRUE)

##########
# Settings of every experiment
set_rows <- lapply(split(runs, runs[SETTING_KEYS], drop=TRUE), function(g) {
   data.frame(g[1, SETTING_KEYS], configs=length(unique(g$config)),
      loops=max(table(g$config)), total_calls=g$total_calls[1], warmup_calls=g$warmup_calls[1],
      energy=if (all(is.na(g$energy_j))) "no" else paste(unique(g$phase), collapse="+"),
      date=paste(unique(format(as.POSIXct(g$timestamp, origin="1970-01-01"), "%Y-%m-%d")), collapse=" "))
})
settings <- do.call(rbind, set_rows)
settings <- settings[order(settings$framework, settings$mode, settings$depth, settings$threads), ]
write_table(settings, file.path(a$out, "settings.csv"))

##########
# CI width relative to the mean, per group
s <- summarise_runs(runs, c("energy_j", "ns_call"))
ci <- data.frame(s[, c(SETTING_KEYS, "config", "label", "runs")],
   ci_rel_energy_pct = 100 * s$energy_j_ci95 / s$energy_j_mean,
   ci_rel_ns_call_pct = 100 * s$ns_call_ci95 / s$ns_call_mean)
write_table(ci, file.path(a$out, "ci-widths.csv"))
message("median relative CI width: energy ", sprintf("%.2f%%", median(ci$ci_rel_energy_pct, na.rm=TRUE)),
        ", time per call ", sprintf("%.2f%%", median(ci$ci_rel_ns_call_pct, na.rm=TRUE)))

##########
# CI width when only the first k runs are used
k_rows <- list()
for (g in split(runs, runs[c(SETTING_KEYS, "config")], drop=TRUE)) {
   g <- g[order(g$loop), ]
   for (k in 3:nrow(g)) {
      if (nrow(g) < 3) break
      x <- g$energy_j[1:k]
      k_rows[[length(k_rows) + 1]] <- data.frame(framework=g$framework[1], k=k,
         energy=100 * ci95(x) / mean(x, na.rm=TRUE),
         ns_call=100 * ci95(g$ns_call[1:k]) / mean(g$ns_call[1:k]))
   }
}
kr <- do.call(rbind, k_rows)
pdf(file.path(a$out, "ci-vs-runs.pdf"), width=9, height=6)
par(mfrow=c(1, 2))
for (m in c("energy", "ns_call")) {
   if (all(is.na(kr[[m]]))) { plot.new(); title(main=paste(m, "(no data)")); next }
   med <- aggregate(kr[[m]], by=list(k=kr$k), FUN=median, na.rm=TRUE)
   q90 <- aggregate(kr[[m]], by=list(k=kr$k), FUN=quantile, probs=0.9, na.rm=TRUE)
   plot(med$k, q90$x, type="n", ylim=c(0, max(q90$x, na.rm=TRUE)), xlab="runs used (first k)",
        ylab="95% CI width / mean (%)", main=if (m == "energy") "Energy" else "Time per call")
   lines(med$k, med$x, type="b", pch=16)
   lines(q90$k, q90$x, type="b", lty=2)
   legend("topright", legend=c("median over groups", "90th percentile"), lty=1:2, pch=c(16, 1), bty="n", cex=0.8)
}
invisible(dev.off())

##########
# Machine info: the configuration.txt each benchmark writes into its results folder
if (length(args) >= 3) {
   files <- list.files(args[3], pattern="^configuration\\.txt$", recursive=TRUE, full.names=TRUE)
   lines <- unlist(lapply(files, function(f) c(paste("==", f), readLines(f, warn=FALSE), "")))
   writeLines(if (length(lines) > 0) lines else "no configuration.txt found", file.path(a$out, "machine.txt"))
   message("wrote ", file.path(a$out, "machine.txt"))
}
message("wrote ci-vs-runs.pdf")