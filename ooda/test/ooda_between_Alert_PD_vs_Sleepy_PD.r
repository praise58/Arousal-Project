set.seed(20260818)
source("/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/code/utilities/Tree Functions.R")
library(HMPTrees)
source("/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/code/utilities/OODA_weighted_unpaired_permutation.R")
data <- read.table("/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/archived_ooda_input/ooda_between_Alert_PD_vs_Sleepy_PD.txt")
numperms <- 1000
n1 <- 22
n2 <- 22
bmp("/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/archived_ooda_input/ooda_between_Alert_PD_vs_Sleepy_PD_mdsplot.bmp")
values <- permutationPvalueUnpaired(data,numperms,n1,n2,plot=TRUE,labels=c("Alert_PD","Sleepy_PD"),enableMC=FALSE)
dev.off()
write.table(values$gstarG1,"/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/archived_ooda_input/ooda_between_Alert_PD_vs_Sleepy_PD_gstar_Alert_PD.txt",sep="\t",col.names=FALSE,row.names=FALSE)
write.table(values$gstarG2,"/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/archived_ooda_input/ooda_between_Alert_PD_vs_Sleepy_PD_gstar_Sleepy_PD.txt",sep="\t",col.names=FALSE,row.names=FALSE)
write.table(values$pvalue,"/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/archived_ooda_input/ooda_between_Alert_PD_vs_Sleepy_PD_pvalue.txt",sep="\t",col.names=FALSE,row.names=FALSE)
write.table(values$observedDistance,"/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/archived_ooda_input/ooda_between_Alert_PD_vs_Sleepy_PD_observed_distance.txt",sep="\t",col.names=FALSE,row.names=FALSE)
write.table(values$permDistances,"/projects/illinois/las/psych/cgratton/member_directories/yif/Arousal/archived_ooda_input/ooda_between_Alert_PD_vs_Sleepy_PD_perm_distances.txt",sep="\t",col.names=FALSE,row.names=FALSE)
