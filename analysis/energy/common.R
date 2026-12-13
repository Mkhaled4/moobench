##########
# common.R - shared helpers for the energy analysis scripts
# (sourced by the other scripts, not run on its own)

# metrics used everywhere, with their axis labels
METRICS <- c(
   energy_j = "Energy per run (J)",
   time_s   = "Run time (s)",
   watts    = "Power (W)",
   nj_call  = "Energy per call (nJ)",
   ns_call  = "Time per call (ns)"
)

##########
# Reading

# reads every runs*.csv below dir (results-*/runs.csv, exp-/parallel-/grid-results-*/runs-*.csv)
read_runs <- function(dir) {
   files <- list.files(dir, pattern="^runs.*\\.csv$", recursive=TRUE, full.names=TRUE)
   if (length(files) == 0) stop("no runs*.csv found below ", dir)
   tables <- lapply(files, function(f) {
      r <- read.csv(f, sep=";", stringsAsFactors=FALSE)
      r$source <- f
      r
   })
   add_derived(bind_fill(tables))
}

# rbind that fills columns missing in older files with NA
bind_fill <- function(tables) {
   cols <- unique(unlist(lapply(tables, names)))
   do.call(rbind, lapply(tables, function(t) {
      for (c in setdiff(cols, names(t))) t[[c]] <- NA
      t[, cols]
   }))
}

# adds the metric columns used by all scripts
add_derived <- function(runs) {
   # energy from the measurement phase (after warm-up) if it was recorded, else from the whole run
   if (is.null(runs$energy_measure_uj)) runs$energy_measure_uj <- NA
   has_measure <- !is.na(runs$energy_measure_uj)
   runs$phase   <- ifelse(has_measure, "measurement", "whole run")
   runs$energy_j <- ifelse(has_measure, runs$energy_measure_uj, runs$energy_uj) / 1e6
   runs$time_s   <- ifelse(has_measure, runs$measure_time_ms, runs$run_time_ms) / 1000
   runs$watts    <- ifelse(has_measure, runs$power_measure_w, runs$power_w)
   runs$nj_call  <- ifelse(has_measure, runs$measure_per_call_nj, runs$energy_per_call_nj)
   # mean_ns is per recursion chain; divide by depth for one method call
   runs$ns_call  <- runs$mean_ns / runs$depth
   runs$setting  <- sprintf("%s, depth %d, threads %d", runs$mode, runs$depth, runs$threads)
   if (any(!has_measure & !is.na(runs$energy_uj))) {
      message("note: some runs have no warm-up barrier reading; their energy includes warm-up (phase = 'whole run')")
   }
   runs
}

##########
# Statistics

SETTING_KEYS <- c("framework", "mode", "depth", "threads")

# 95% CI half-width; t distribution, since there are only ~10 runs per group
ci95 <- function(x) {
   x <- x[!is.na(x)]
   if (length(x) < 2) return(NA)
   qt(0.975, length(x) - 1) * sd(x) / sqrt(length(x))
}

# mean, sd, CV, CI per framework, setting and config
summarise_runs <- function(runs, metrics=names(METRICS)) {
   keys <- c(SETTING_KEYS, "config", "label")
   rows <- lapply(split(runs, runs[keys], drop=TRUE), function(g) {
      out <- g[1, keys]
      out$runs  <- nrow(g)
      out$phase <- paste(unique(g$phase), collapse="+")
      for (m in metrics) {
         x <- g[[m]]
         out[[paste0(m, "_mean")]] <- mean(x, na.rm=TRUE)
         out[[paste0(m, "_sd")]]   <- sd(x, na.rm=TRUE)
         out[[paste0(m, "_cv")]]   <- sd(x, na.rm=TRUE) / mean(x, na.rm=TRUE)
         out[[paste0(m, "_ci95")]] <- ci95(x)
      }
      out
   })
   res <- do.call(rbind, rows)
   res[order(res$framework, res$mode, res$depth, res$threads, res$config), ]
}

p_value <- function(x, y, test) {
   x <- x[!is.na(x)]
   y <- y[!is.na(y)]
   if (length(x) < 2 || length(y) < 2) return(NA)
   tryCatch(
      if (test == "welch") t.test(x, y)$p.value else wilcox.test(x, y, exact=FALSE)$p.value,
      error=function(e) NA)
}

# compares each config with config 0 (against="baseline") or with the config before it (against="previous"):
# difference, %, Welch and Mann-Whitney p-values per metric
compare_configs <- function(runs, against="baseline",
                            metrics=c("energy_j", "ns_call", "watts", "time_s")) {
   rows <- list()
   for (g in split(runs, runs[SETTING_KEYS], drop=TRUE)) {
      configs <- sort(unique(g$config))
      for (i in seq_along(configs)[-1]) {
         ref_cfg <- if (against == "baseline") 0 else configs[i - 1]
         ref <- g[g$config == ref_cfg, ]
         e   <- g[g$config == configs[i], ]
         if (nrow(ref) == 0 || configs[i] == ref_cfg) next
         out <- e[1, c(SETTING_KEYS, "config", "label")]
         out$compared_to <- ref_cfg
         for (m in metrics) {
            r <- mean(ref[[m]], na.rm=TRUE)
            v <- mean(e[[m]], na.rm=TRUE)
            out[[paste0(m, "_delta")]]   <- v - r
            out[[paste0(m, "_pct")]]     <- 100 * (v / r - 1)
            out[[paste0(m, "_p_welch")]] <- p_value(e[[m]], ref[[m]], "welch")
            out[[paste0(m, "_p_mw")]]    <- p_value(e[[m]], ref[[m]], "mw")
         }
         rows[[length(rows) + 1]] <- out
      }
   }
   if (length(rows) == 0) return(NULL)
   do.call(rbind, rows)
}

write_table <- function(t, file) {
   if (is.null(t)) return(invisible())
   write.table(t, file=file, sep=";", quote=FALSE, row.names=FALSE)
   message("wrote ", file)
}

##########
# Plots (base R)

# bars of one metric per config, with 95% CI whiskers; s = summarise_runs() rows of one setting
plot_bars_ci <- function(s, metric, main="") {
   m  <- s[[paste0(metric, "_mean")]]
   ci <- s[[paste0(metric, "_ci95")]]
   if (all(is.na(m))) { plot.new(); title(main=paste(main, "(no data)")); return(invisible()) }
   top <- max(m + ifelse(is.na(ci), 0, ci), na.rm=TRUE)
   x <- barplot(m, names.arg=s$label, las=2, ylim=c(0, top * 1.1),
                ylab=METRICS[[metric]], main=main, col="grey80", cex.names=0.7)
   ok <- !is.na(ci) & ci > 0
   suppressWarnings(arrows(x[ok], (m - ci)[ok], x[ok], (m + ci)[ok], angle=90, code=3, length=0.04))
}

# lines of one metric against x (depth or threads), one line per config, 95% CI as whiskers
plot_lines_ci <- function(s, x, metric, main="", log_x=FALSE) {
   m <- s[[paste0(metric, "_mean")]]
   if (all(is.na(m))) { plot.new(); title(main=paste(main, "(no data)")); return(invisible()) }
   ci <- s[[paste0(metric, "_ci95")]]
   ci[is.na(ci)] <- 0
   configs <- sort(unique(s$config))
   cols <- seq_along(configs)
   plot(range(s[[x]]), range(c(m - ci, m + ci), na.rm=TRUE), type="n",
        log=if (log_x) "x" else "", xlab=x, ylab=METRICS[[metric]], main=main)
   for (i in seq_along(configs)) {
      d <- s[s$config == configs[i], ]
      d <- d[order(d[[x]]), ]
      dm <- d[[paste0(metric, "_mean")]]
      dc <- d[[paste0(metric, "_ci95")]]
      dc[is.na(dc)] <- 0
      lines(d[[x]], dm, type="b", pch=16, col=cols[i])
      ok <- dc > 0
      suppressWarnings(arrows(d[[x]][ok], (dm - dc)[ok], d[[x]][ok], (dm + dc)[ok],
             angle=90, code=3, length=0.03, col=cols[i]))
   }
}

# one legend for all configs, below the panels of the current page (needs oma[1] >= 3)
legend_below <- function(s) {
   configs <- sort(unique(s$config))
   labels <- s$label[match(configs, s$config)]
   par(fig=c(0, 1, 0, 1), oma=c(0, 0, 0, 0), mar=c(0, 0, 0, 0), new=TRUE)
   plot.new()
   legend("bottom", legend=labels, col=seq_along(configs), lty=1, pch=16,
          horiz=TRUE, cex=0.8, bty="n")
}

##########
# Used by the section scripts (A-E, methodology)

# reads the table written by collect-runs.R
read_all <- function(file) {
   add_derived(read.csv(file, sep=";", stringsAsFactors=FALSE))
}

# usage check shared by the section scripts: Rscript <script> <all-runs.csv> <output dir>
section_args <- function(name) {
   args <- commandArgs(trailingOnly=TRUE)
   if (length(args) < 2) stop("usage: Rscript ", name, " <all-runs.csv> <output dir>")
   dir.create(args[2], recursive=TRUE, showWarnings=FALSE)
   list(runs=read_all(args[1]), out=args[2])
}

# the settings (mode, depth, threads) that occur, in a stable order
settings_of <- function(runs) {
   s <- unique(runs[, c("mode", "depth", "threads")])
   s <- s[order(s$mode, s$depth, s$threads), ]
   s$setting <- sprintf("%s, depth %d, threads %d", s$mode, s$depth, s$threads)
   s
}

# rows of d that belong to setting st (one row of settings_of)
in_setting <- function(d, st) {
   d[d$mode == st$mode & d$depth == st$depth & d$threads == st$threads, ]
}

# one colour per framework, the same in every plot
framework_colours <- function(frameworks) {
   all <- sort(unique(frameworks))
   setNames(hcl.colors(max(length(all), 2), "Dark 3")[seq_along(all)], all)
}

# levels.csv (framework;config;level): which config of each framework stands for which feature level
LEVELS <- c("none", "inactive", "collecting", "writing")
read_levels <- function(file) {
   l <- read.csv(file, sep=";", stringsAsFactors=FALSE, comment.char="#")
   l$level <- factor(l$level, levels=LEVELS)
   l
}
