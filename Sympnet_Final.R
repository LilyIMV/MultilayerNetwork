library(qgraph)
library(bootnet)
library(networktools)
library(gplots)


#calculating symptom network using spearman corr. tuning is 0.5 as recommended by Epskamp (2017)
mynetwork <- estimateNetwork(s_symp_val, default="ggmModSelect", corMethod="spearman", tuning=0.5)






