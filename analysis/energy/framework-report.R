##########
# framework-report.R - results of each framework on its own
#
# usage: Rscript framework-report.R <results dir> <output dir>
#   <results dir>: a framework folder (e.g. frameworks/Kieker-java) or any folder with runs*.csv below it
#   writes <output dir>/<framework>/: summary.csv, overhead.csv, step-cost.csv, per-config.pdf, scaling.pdf

args <- commandArgs(trailingOnly=TRUE)
if (length(args) < 2) stop("usage: Rscript framework-report.R <results dir> <output dir>")

# common.R lies next to this script
script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE))
source(file.path(dirname(normalizePath(script_file)), "common.R"))

runs <- read_runs(args[1])

for (fw in unique(runs$framework)) {
   r <- runs[runs$framework == fw, ]
   out <- file.path(args[2], fw)
   dir.create(out, recursive=TRUE, showWarnings=FALSE)
   message("== ", fw, ": ", nrow(r), " runs")

   ##########
   # Tables
   s <- summarise_runs(r)
   write_table(s, file.path(out, "summary.csv"))
   write_table(compare_configs(r, "baseline"), file.path(out, "overhead.csv"))
   write_table(compare_configs(r, "previous"), file.path(out, "step-cost.csv"))

   # short console version: mean +- CI of energy and time per call
   print(data.frame(
      setting = paste(s$mode, s$depth, s$threads),
      config  = s$label,
      runs    = s$runs,
      energy_J  = sprintf("%.3f +- %.3f", s$energy_j_mean, s$energy_j_ci95),
      power_W   = sprintf("%.2f", s$watts_mean),
      ns_call   = sprintf("%.1f +- %.1f", s$ns_call_mean, s$ns_call_ci95),
      nJ_call   = sprintf("%.1f", s$nj_call_mean)
   ), row.names=FALSE)

   ##########
   # Per config: one page per setting
   pdf(file.path(out, "per-config.pdf"), width=11, height=8.5)
   for (key in unique(r$setting[order(r$mode, r$depth, r$threads)])) {
      rs <- r[r$setting == key, ]
      ss <- s[paste(s$mode, s$depth, s$threads) == paste(rs$mode[1], rs$depth[1], rs$threads[1]), ]
      par(mfrow=c(2, 2), mar=c(10, 5, 3, 1), oma=c(0, 0, 2, 0))
      plot_bars_ci(ss, "energy_j", "Energy per run")
      plot_bars_ci(ss, "ns_call", "Time per call")
      plot_bars_ci(ss, "watts", "Power")
      if (all(is.na(rs$energy_j))) {
         plot.new(); title(main="Energy per run (no data)")
      } else {
         boxplot(energy_j ~ factor(label, levels=unique(label[order(config)])), data=rs,
                 las=2, xlab="", ylab=METRICS[["energy_j"]], main="Energy per run, all runs",
                 cex.axis=0.7)
      }
      mtext(paste(fw, "-", key), outer=TRUE, cex=1.2)
   }
   dev.off()

   ##########
   # Scaling: only when depth or threads vary
   pages <- list()
   for (m in c("DEPTH", "THREADS")) {
      x  <- if (m == "DEPTH") "depth" else "threads"
      sm <- s[s$mode == m, ]
      if (length(unique(sm[[x]])) > 1) pages[[m]] <- list(s=sm, x=x)
   }
   if (length(pages) > 0) {
      pdf(file.path(out, "scaling.pdf"), width=11, height=8.5)
      for (p in pages) {
         par(mfrow=c(2, 2), mar=c(5, 5, 3, 1), oma=c(3, 0, 2, 0))
         log_x <- p$x == "depth"
         plot_lines_ci(p$s, p$x, "energy_j", "Energy per run", log_x)
         plot_lines_ci(p$s, p$x, "ns_call", "Time per call", log_x)
         plot_lines_ci(p$s, p$x, "watts", "Power", log_x)
         plot_lines_ci(p$s, p$x, "nj_call", "Energy per call", log_x)
         mtext(paste(fw, "- scaling over", p$x), outer=TRUE, cex=1.2)
         legend_below(p$s)
      }
      dev.off()
      message("wrote ", file.path(out, "scaling.pdf"))
   }
}