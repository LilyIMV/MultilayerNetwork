#import mean of brain network
mean_a1<-#FILENAME
mean_th<-#FILENAME

symp_network<-mynetwork$graph

intcor_a1<-myintcor_a1
intcor_th<-myintcor_th

#build supra adjanceny matrix
supra_m_a1 <- matrix(0, nrow=total, ncol=total)
supra_m_a1[1:total_symp, (total_symp+1):total]<- intcor_a1
supra_m_a1[lower.tri(supra_m_a1)] <- t(supra_m_a1)[lower.tri(supra_m_a1)]
supra_m_a1[1:total_symp, 1:total_symp]<- symp_network
supra_m_a1[(total_symp+1):total, (total_symp+1):total]<- mean_a1

supra_m_th <- matrix(0, nrow=total, ncol=total)
supra_m_th[1:total_symp, (total_symp+1):total]<- intcor_th
supra_m_th[lower.tri(supra_m_th)] <- t(supra_m_th)[lower.tri(supra_m_th)]
supra_m_th[1:total_symp, 1:total_symp]<- symp_network
supra_m_th[(total_symp+1):total, (total_symp+1):total]<- mean_th

#name supra adjanceny matrix
colnames(supra_m_a1)<-lo_names
rownames(supra_m_a1)<-lo_names

colnames(supra_m_th)<-lo_names
rownames(supra_m_th)<-lo_names


