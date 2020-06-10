#bootstrap is set to false so all data entries will be considered
bootstrap=FALSE
#run all scripts to create communities
source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/functions.R')
#change the data_processing file to include your files
source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/data_processing.R')
source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/Sympnet_Final.R')
source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/Interlayer_Final.R')
source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/Multilayer_Network.R')

library(boot)

#compare and bootstrap sympnet

boot1 <- bootnet(mynetwork, nBoot=1000, nCores=8, type="case")

corStability(boot1)

#all entries
mynetwork_all <- estimateNetwork(symp_val, default="ggmModSelect", corMethod="spearman", tuning=0.5)

boot2 <- bootnet(mynetwork_all, nBoot=1000, nCores=8, type="case")

corStability(boot2)

#leave one out analyses of the communities

num_entries<-dim(final_data)[1]
lo_boot_comm_a1<-list()
lo_boot_comm_th<-list()
iter=0
bootstrap=TRUE

for (item in 0:num_entries){
  selected<-setdiff(c(1:num_entries), item)
  source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/data_processing.R', echo=FALSE)
  source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/Sympnet_Final.R', echo=FALSE)
  source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/Interlayer_Final.R', echo=FALSE)
  source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/Multilayer_Network.R', echo=FALSE)
  source('M:/KNW/Neuro_Oncology/personality_multilayer/R_code/communities.R', echo=FALSE)
  lo_boot_comm_a1<-list.append(lo_boot_comm_a1, s_constant_communities_a1)
  lo_boot_comm_th<-list.append(lo_boot_comm_th, s_constant_communities_th)
  print(paste0(item, "/", num_entries))
}

#calculate the communities that are constant throughout each iteration

groups_temp_a1<-constant_neighbours(lo_boot_comm_a1)[[2]]
groups_temp_th<-constant_neighbours(lo_boot_comm_th)[[2]]

#calculate the communities that where the co-membership values of each node 
#of the community is > 0.99

result_a1<-result_bootstrap(lo_boot_comm_a1, 0.99, 4)
boot_communities_a1<-result_a1[[1]]
P_a1<-result_a1[[2]]
M_a1<-result_a1[[3]]
C_a1<-result_a1[[4]]

#filter out duplicates of lower alpha (must be altered for different data set)
boot_group1_a1<-boot_communities_a1[[1]]
boot_group2_a1<-boot_communities_a1[[2]]
boot_group3_a1<-boot_communities_a1[[3]]
boot_group4_a1<-boot_communities_a1[[4]]

#combine all unique groups
final_boot_communities_a1<-list(
  boot_group1_a1,
  boot_group2_a1,
  boot_group3_a1,
  boot_group4_a1
)
#name the list of all unique groups
names(final_boot_communities_a1)<-c("group 1","group 2","group 3","group 4")

#select graph st only the nodes of all communties occur
col_row_num_a1<-sort(unlist(final_boot_communities_a1))
boot_connected_graph_a1_0.2<-graph_a1_0.2[col_row_num_a1, col_row_num_a1]

boot_lo_groups_a1<-scale_comm(final_boot_communities_a1)
names(boot_lo_groups_a1)<-names(final_boot_communities_a1)

#calculate the communities that where the co-membership values of each node 
#of the community is > 0.99
result_th<-result_bootstrap(lo_boot_comm_th, 0.99, 3)
boot_communities_th<-result_th[[1]]
P_th<-result_th[[2]]
M_th<-result_th[[3]]
C_th<-result_th[[4]]

#filter out duplicates of theta (must be altered for different data set)
boot_group1_th<-boot_communities_th[[1]]
boot_group2_th<-boot_communities_th[[2]]
boot_group3_th<-boot_communities_th[[3]]
boot_group4_th<-boot_communities_th[[4]]
boot_group5_th<-boot_communities_th[[5]]

#combine all unique groups
final_boot_communities_th<-list(
  boot_group1_th,
  boot_group2_th,
  boot_group3_th,
  boot_group4_th,
  boot_group5_th
)
#name the list of all unique groups
names(final_boot_communities_th)<-c("group 1","group 2","group 3","group 4", "group 5")

#select graph st only the nodes of all communties occur
col_row_num_th<-sort(unlist(final_boot_communities_th))
boot_connected_graph_th_0.2<-graph_th_0.2[col_row_num_th, col_row_num_th]

boot_lo_groups_th<-scale_comm(final_boot_communities_th)
names(boot_lo_groups_th)<-names(final_boot_communities_th)


