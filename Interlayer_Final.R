library(qgraph)
library(dplyr)
library(bootnet)
library(gplots)
library(ppcor)
library(psych)

brai_ec_a1<-s_evc_a1
brai_ec_th<-s_evc_th

#define subgroups of questionaires
all_symp <- length(symp_c)  
sf_36<- 1:8
bcm <- 9:15
cis <- 16:19
cesd <- 20:28

visual<-c(22,23,24,25,27,28,61,62,63,64,66,67)
somatomotor <- c(12,13,14,16,29,51,52,53,55,68)
attention <- c(9,15,39,48,54,78)
limbic <- c(1,2,3,5,32,34,40,41,42,44,71,73)
frontoparietal <- c(6,7,8,17,18,37,45,46,47,56,57,76)
default <- c(4,10,11,19,20,21,26,30,31,33,35,36,38,43,49,50,58,59,60,65,69,70,72,74,75,77)

#define matrix of subgroups of questionnaires as well as dimensions of these matrices

symp_val_used <- s_symp_val
total_symp <- dim(symp_val_used)[2]
total_brai <- dim(brai_ec_a1)[2]
total <- total_symp+total_brai

total_data_a1<-as.data.frame(c(symp_val_used,brai_ec_a1))
total_data_th<-as.data.frame(c(symp_val_used,brai_ec_th))

#calculate correlations and enter these in a square adjancency matrix

cor_a1 <- corr.test(symp_val_used, brai_ec_a1, method = "spearman", 
                     adjust= "none")
myintcor_a1 <- cor_a1$r
myintcor_a1.p <- cor_a1$p

cor_th <- corr.test(symp_val_used, brai_ec_th, method = "spearman", 
                    adjust= "none")
myintcor_th <- cor_th$r
myintcor_th.p <- cor_th$p


cormat_a1 <- matrix(0, nrow=total, ncol=total)
cormat_a1[1:total_symp, (total_symp+1):total]<- myintcor_a1
cormat_a1[lower.tri(cormat_a1)] <- t(cormat_a1)[lower.tri(cormat_a1)]

cormat_th <- matrix(0, nrow=total, ncol=total)
cormat_th[1:total_symp, (total_symp+1):total]<- myintcor_th
cormat_th[lower.tri(cormat_th)] <- t(cormat_th)[lower.tri(cormat_th)]

#select significant correlations and enter these in a square adjancency matrix



s_myintcor_a1 <- cor.sign(myintcor_a1, myintcor_a1.p, 0.1)
colnames(s_myintcor_a1)<-colnames(brai_ec_a1)
rownames(s_myintcor_a1)<-colnames(symp_val_used)
s_cormat_a1 <- matrix(0, nrow=total, ncol=total)
s_cormat_a1[1:total_symp, (total_symp+1):total]<- s_myintcor_a1
s_cormat_a1[lower.tri(s_cormat_a1)] <- t(s_cormat_a1)[lower.tri(s_cormat_a1)]

s_myintcor_th <- cor.sign(myintcor_th, myintcor_th.p, 0.1)
colnames(s_myintcor_th)<-colnames(brai_ec_a1)
rownames(s_myintcor_th)<-colnames(symp_val_used)
s_cormat_th <- matrix(0, nrow=total, ncol=total)
s_cormat_th[1:total_symp, (total_symp+1):total]<- s_myintcor_th
s_cormat_th[lower.tri(s_cormat_th)] <- t(s_cormat_th)[lower.tri(s_cormat_th)]


#naming the rows and columns of new adjacency matrices

lo_names<-c(as.array(colnames(symp_val_used)), 1:total_brai)
colnames(cormat_a1)<-lo_names
rownames(cormat_a1)<-lo_names
colnames(cormat_th)<-lo_names
rownames(cormat_th)<-lo_names
colnames(s_cormat_a1)<-colnames(cormat_a1)
rownames(s_cormat_th)<-rownames(cormat_a1)
colnames(s_cormat_a1)<-colnames(cormat_a1)
rownames(s_cormat_th)<-rownames(cormat_a1)





