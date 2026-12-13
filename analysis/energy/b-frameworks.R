##########
# b-frameworks.R - section B: framework vs framework at comparable feature levels
#
# usage: Rscript b-frameworks.R <all-runs.csv> <output dir> [levels.csv]
#   levels.csv (default: next to this script) maps each framework's configs to none / inactive / collecting / writing
#   tables: levels.csv (overhead per framework and level), ranking.csv, step-cost.csv
#   plots:  levels.pdf (overhead per level, rank plot, energy stacked by level)

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE))
script_dir <- dirname(normalizePath(script_file))
source(file.path(script_dir, "common.R"))
a <- section_args("b-frameworks.R")
args <- commandArgs(trailingOnly=TRUE)
levels_file <- if (length(args) >= 3) args[3] else file.path(script_dir, "levels.csv")
lv <- read_levels(levels_file)

if (all(is.na(a$runs$energy_j))) stop("no runs with energy data")
runs <- merge(a$runs, lv, by=c("framework", "config"))
missing <- setdiff(unique(a$runs$framework), unique(lv$framework))
if (length(missing) > 0) message("note: not in ", levels_file, ", left out: ", paste(missing, collapse=", "))
if (nrow(runs) == 0) stop("no runs match ", levels_file)

##########
# Overhead of each level vs the framework's own config 0 ("none")
o <- compare_configs(runs, "baseline")
o <- merge(o, lv, by=c("framework", "config"))
tab <- data.frame(o[, c(SETTING_KEYS, "level", "config", "label")],
   energy_pct = o$energy_j_pct, time_call_pct = o$ns_call_pct, power_pct = o$watts_pct,
   energy_p_welch = o$energy_j_p_welch)
tab <- tab[order(tab$mode, tab$depth, tab$threads, tab$level, tab$framework), ]
write_table(tab, file.path(a$out, "levels.csv"))

##########
# Ranking per setting and level: same order of frameworks for time and energy?
rank_rows <- list()
for (g in split(tab, tab[c("mode", "depth", "threads", "level")], drop=TRUE)) {
   g$time_rank   <- rank(g$time_call_pct)
   g$energy_rank <- rank(g$energy_pct)
   g$spearman <- if (nrow(g) >= 3) cor(g$time_rank, g$energy_rank, method="spearman") else NA
   rank_rows[[length(rank_rows) + 1]] <- g[, c(SETTING_KEYS, "level", "label", "time_rank", "energy_rank", "spearman")]
}
ranking <- do.call(rbind, rank_rows)
write_table(ranking, file.path(a$out, "ranking.csv"))

##########
# Step cost: each level vs the level before it, within a framework
step_rows <- list()
s <- summarise_runs(runs, c("energy_j", "ns_call"))
s <- merge(s, lv, by=c("framework", "config"))
for (g in split(s, s[SETTING_KEYS], drop=TRUE)) {
   g <- g[order(g$level), ]
   if (nrow(g) < 2) next
   step_rows[[length(step_rows) + 1]] <- data.frame(g[-1, SETTING_KEYS],
      from = as.character(g$level[-nrow(g)]), to = as.character(g$level[-1]),
      energy_j_step = diff(g$energy_j_mean), ns_call_step = diff(g$ns_call_mean),
      energy_j_level = g$energy_j_mean[-1])
}
steps <- do.call(rbind, step_rows)
write_table(steps, file.path(a$out, "step-cost.csv"))

##########
# Plots: one page per setting
cols <- framework_colours(tab$framework)
pdf(file.path(a$out, "levels.pdf"), width=11, height=8.5)
for (i in seq_len(nrow(settings_of(tab)))) {
   st <- settings_of(tab)[i, ]
   t <- in_setting(tab, st)
   fws <- sort(unique(t$framework))
   lvls <- levels(droplevels(t$level))
   m <- matrix(NA, nrow=length(fws), ncol=length(lvls), dimnames=list(fws, lvls))
   m[cbind(t$framework, as.character(t$level))] <- t$energy_pct

   par(mfrow=c(2, 2), mar=c(5, 5, 3, 1), oma=c(0, 0, 2, 0))
   barplot(m, beside=TRUE, col=cols[fws], ylab="Energy overhead vs config 0 (%)",
           main="Energy overhead per level", legend.text=fws, args.legend=list(x="topleft", bty="n", cex=0.7))

   # rank plot: on the diagonal = same rank for time and energy
   r <- in_setting(ranking, st)
   plot(r$time_rank, r$energy_rank, pch=16, col=cols[r$framework], xlab="Rank by time overhead",
        ylab="Rank by energy overhead", main="Time rank vs energy rank (all levels)")
   abline(0, 1, lty=2, col="grey50")
   text(r$time_rank, r$energy_rank, labels=substr(r$level, 1, 4), pos=4, cex=0.6)

   # stacked: energy at "none" + what each level adds (negative steps shown as 0)
   sp <- in_setting(steps, st)
   base <- in_setting(s, st)
   base <- base[base$level == "none", ]
   stack <- matrix(0, nrow=length(LEVELS), ncol=length(fws), dimnames=list(LEVELS, fws))
   stack["none", base$framework] <- base$energy_j_mean
   for (k in seq_len(nrow(sp))) stack[sp$to[k], sp$framework[k]] <- max(sp$energy_j_step[k], 0)
   barplot(stack, col=gray.colors(4, 0.9, 0.3), ylab=METRICS[["energy_j"]], las=2, cex.names=0.7,
           main="Energy by feature level", legend.text=LEVELS, args.legend=list(x="topleft", bty="n", cex=0.7))
   if (any(sp$energy_j_step < 0)) mtext("some steps are negative and shown as 0", side=1, line=4, cex=0.6)
   plot.new()
   mtext(st$setting, outer=TRUE, cex=1.2)
}
invisible(dev.off())
message("wrote levels.pdf")