##########
# collect-runs.R - merges every runs*.csv below a folder into one table
#
# usage: Rscript collect-runs.R <frameworks dir> <output file>
#   e.g. Rscript collect-runs.R frameworks analysis-out/all-runs.csv
#   finds results-*/runs.csv and exp-/parallel-/grid-results-*/runs-*.csv of every framework

args <- commandArgs(trailingOnly=TRUE)
if (length(args) < 2) stop("usage: Rscript collect-runs.R <frameworks dir> <output file>")

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE))
source(file.path(dirname(normalizePath(script_file)), "common.R"))

runs <- read_runs(args[1])

# the same setting measured in more than one experiment (different timestamps) is kept, but reported
dup <- aggregate(timestamp ~ framework + mode + depth + threads + config, data=runs,
                 FUN=function(t) length(unique(t)))
dup <- dup[dup$timestamp > 1, ]
if (nrow(dup) > 0) {
   message("note: ", nrow(dup), " framework/setting/config groups come from more than one experiment:")
   print(dup, row.names=FALSE)
}

dir.create(dirname(args[2]), recursive=TRUE, showWarnings=FALSE)
write_table(runs, args[2])

counts <- aggregate(loop ~ framework + mode, data=runs, FUN=length)
names(counts)[3] <- "runs"
print(counts, row.names=FALSE)