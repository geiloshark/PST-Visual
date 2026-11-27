# Isolated .ff2 summary benchmark, using a precomputed trajectory to exclude
# projection runtime. Run each implementation in a separate R process:
# Rscript pstom/tests/benchmark-dot-pdyn.R
# PSTOM_DOT_PDYN_SOURCE=/path/to/original.R Rscript pstom/tests/benchmark-dot-pdyn.R
# Linux reports peak process RSS; R's vector-heap maximum is also reported.
args <- commandArgs(FALSE)
script <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
if (!is.na(script) && file.exists(script)) {
root <- normalizePath(file.path(dirname(script), ".."))
path <- Sys.getenv("PSTOM_DOT_PDYN_SOURCE", file.path(root, "R", "dot-pdyn.R"))
env <- new.env(parent = globalenv())
sys.source(path, envir = env)
nages <- 31L
ntime <- 1000L
siter <- 200L
trajectory <- outer(seq_len(nages), seq_len(ntime), function(a, t) {
  exp(-a / 12) * (1 + 0.01 * sin(t / 30))
})
env$.pdyn2_proj <- function(...) trajectory
dims <- list2env(list(NAGES = nages, NTIME = ntime, SITER = siter))
survival <- matrix(0.8, siter, ntime)
epsilon <- matrix(1, siter, ntime)
invisible(gc(reset = TRUE))
elapsed <- system.time(
  result <- env$.ff2(0.02, 2, survival, 0.7, 0.9, epsilon, 2, 1, exp(0.08), dims)
)
heap <- gc()
cat("Source:", path, "\n")
if (file.exists("/proc/self/status")) {
  peak <- grep("^VmHWM:", readLines("/proc/self/status"), value = TRUE)
  peak_kib <- as.numeric(strsplit(trimws(sub("VmHWM:", "", peak)), "\\s+")[[1]][1])
  cat(sprintf("Peak process RSS: %.1f MiB\n", peak_kib / 1024))
}
cat(sprintf("Peak R vector heap: %.1f MiB; elapsed: %.3f s\n",
            heap["Vcells", "max used"] * 8 / 1024^2, elapsed[["elapsed"]]))
cat("Summary:", paste(signif(unlist(result)[1:4], 12), collapse = ", "), "\n")
} else {
  message("Standalone benchmark; run with Rscript pstom/tests/benchmark-dot-pdyn.R")
}
