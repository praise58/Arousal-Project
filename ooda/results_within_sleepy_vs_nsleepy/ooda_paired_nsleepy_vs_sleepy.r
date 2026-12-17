if (!requireNamespace("HMPTrees", quietly = TRUE)) stop("HMPTrees is not installed in this R.")
set.seed(1)
source("C:/Users/tempu/Arousal-Project/toolbox/ooda_scripts/Tree Functions.R")
library(HMPTrees)
source("C:/Users/tempu/Arousal-Project/ooda/ooda_weighted_paired_permutation.R")
data <- read.table("C:/Users/tempu/Arousal-Project/ooda/results_within_sleepy_vs_nsleepy/ooda_paired_nsleepy_vs_sleepy.txt")
numperms <- 1000
groupsize <- 17
png("C:/Users/tempu/Arousal-Project/ooda/results_within_sleepy_vs_nsleepy/ooda_paired_nsleepy_vs_sleepy_mdsplot.png", width = 900, height = 800)
values <- permutationPvalue(data, numperms, groupsize, plot = TRUE, title = "OODA: nsleepy vs sleepy", labels = c("nsleepy", "sleepy"), enableMC = FALSE)
dev.off()
write.table(values$gstarG1, "C:/Users/tempu/Arousal-Project/ooda/results_within_sleepy_vs_nsleepy/ooda_paired_nsleepy_vs_sleepy_gstar_nsleepy.txt", sep = "\t", col.names = FALSE, row.names = FALSE)
write.table(values$gstarG2, "C:/Users/tempu/Arousal-Project/ooda/results_within_sleepy_vs_nsleepy/ooda_paired_nsleepy_vs_sleepy_gstar_sleepy.txt", sep = "\t", col.names = FALSE, row.names = FALSE)
write.table(values$pvalue, "C:/Users/tempu/Arousal-Project/ooda/results_within_sleepy_vs_nsleepy/ooda_paired_nsleepy_vs_sleepy_pvalue.txt", sep = "\t", col.names = FALSE, row.names = FALSE)
