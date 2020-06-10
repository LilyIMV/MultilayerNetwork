library(R.matlab)
library(stringr)

#define subgroups of questionaires
all <- 1:32
sf_36<- 1:8
bcm <- 9:15
cis <- 16:19
cesd <- 20:28

symp_val <- #FILENAME

evc_mat_a1<-#FILENAME
evc_mat_th<-#FILENAME

all_values<-cbind(symp_val, evc_mat_a1, evc_mat_th)
symp_c<-1:(dim(symp_val)[2])
evc_a1_c<-((symp_c[length(symp_c)]+1):(symp_c[length(symp_c)]+78))
evc_th_c<-((evc_a1_c[length(evc_a1_c)]+1): (evc_a1_c[length(evc_a1_c)]+78))


#ensure that there are no empty entries by removing incomplete rows
final_data<-all_values[complete.cases(evc_mat_a1), ]

#if bootstrap is TRUE it selects the data based on predefined variable
#selected
if (bootstrap==TRUE){
final_data<-final_data[selected, ]}

#names the different data sets, symp_val contains all values of the questionnaire
s_symp_val<- final_data[, symp_c]
s_evc_a1<- final_data[, evc_a1_c]
s_evc_th<- final_data[, evc_th_c]


