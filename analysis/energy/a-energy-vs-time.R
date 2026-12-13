##########
# a-energy-vs-time.R - section A: energy overhead vs time overhead
#
# usage: Rscript a-energy-vs-time.R <all-runs.csv> <output dir>
#   tables: overhead.csv, correlation.csv
#   plots:  overhead.pdf (energy % vs time % and power %), scatter.pdf (run time vs energy)

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE))
source(file.path(dirname(normalizePath(script_file)), "common.R"))
a <- section_args("a-energy-vs-time.R")
runs <- a$runs[!is.na(a$runs$energy_j), ]
if (nrow(runs) == 0) stop("no runs with energy data")

##########
# Overhead of each config vs its own config 0
o <- compare_configs(runs, "baseline")
s <- summarise_runs(runs, c("nj_call", "ns_call"))
o <- merge(o, s[, c(SETTING_KEYS, "config", "nj_call_mean", "ns_call_mean")],
           by=c(SETTING_KEYS, "config"), sort=FALSE)
tab <- data.frame(
   o[, c(SETTING_KEYS, "config", "label")],
   energy_pct      = o$energy_j_pct,
   time_call_pct   = o$ns_call_pct,
   run_time_pct    = o$time_s_pct,
   power_pct       = o$watts_pct,
   # > 1: energy grows faster than time per call
   ratio_energy_time = o$energy_j_pct / o$ns_call_pct,
   nj_call         = o$nj_call_mean,
   ns_call         = o$ns_call_mean,
   energy_p_welch  = o$energy_j_p_welch,
   power_p_welch   = o$watts_p_welch
)
tab <- tab[order(tab$framework, tab$mode, tab$depth, tab$threads, tab$config), ]
write_table(tab, file.path(a$out, "overhead.csv"))

##########
# Correlation of energy with run time across runs (all configs of a framework and setting)
cor_rows <- lapply(split(runs, runs[SETTING_KEYS], drop=TRUE), function(g) {
   if (nrow(g) < 3) return(NULL)
   data.frame(g[1, SETTING_KEYS], runs=nrow(g),
      pearson  = cor(g$time_s, g$energy_j, method="pearson"),
      spearman = cor(g$time_s, g$energy_j, method="spearman"))
})
corr <- do.call(rbind, cor_rows)
all_cor <- data.frame(framework="ALL", mode="ALL", depth=NA, threads=NA, runs=nrow(runs),
   pearson=cor(runs$time_s, runs$energy_j), spearman=cor(runs$time_s, runs$energy_j, method="spearman"))
write_table(rbind(corr, all_cor), file.path(a$out, "correlation.csv"))

##########
# Plots: one page per setting
cols <- framework_colours(runs$framework)

pdf(file.path(a$out, "overhead.pdf"), width=11, height=8.5)
for (i in seq_len(nrow(settings_of(tab)))) {
   st <- settings_of(tab)[i, ]
   t <- in_setting(tab, st)
   names <- paste(t$framework, t$label, sep=": ")
   par(mfrow=c(2, 1), mar=c(3, 5, 3, 1), oma=c(12, 0, 2, 0))
   barplot(rbind(t$energy_pct, t$time_call_pct), beside=TRUE, col=c("darkorange", "steelblue"),
           ylab="Overhead vs config 0 (%)", main="Energy overhead vs time-per-call overhead",
           legend.text=c("energy", "time per call"), args.legend=list(x="topleft", bty="n"))
   par(mar=c(1, 5, 3, 1))
   barplot(t$power_pct, names.arg=names, las=2, cex.names=0.7, col=cols[t$framework],
           ylab="Power overhead (%)", main="Power overhead (higher = more watts, not only longer runs)")
   mtext(st$setting, outer=TRUE, cex=1.2)
}
invisible(dev.off())

pdf(file.path(a$out, "scatter.pdf"), width=9, height=7)
for (i in seq_len(nrow(settings_of(runs)))) {
   st <- settings_of(runs)[i, ]
   g <- in_setting(runs, st)
   plot(g$time_s, g$energy_j, col=cols[g$framework], pch=16,
        xlab=METRICS[["time_s"]], ylab=METRICS[["energy_j"]], main=paste("Run time vs energy -", st$setting))
   legend("topleft", legend=names(cols), col=cols, pch=16, bty="n", cex=0.8)
}
invisible(dev.off())
message("wrote overhead.pdf, scatter.pdf")