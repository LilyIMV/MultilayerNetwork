library(igraph)
library(robustbase)
library(rlist)
graphcolours<- c("chartreuse4", "brown3", "lightblue", "lightsalmon", "cornflowerblue", 
                 "darkcyan","darkgoldenrod1", "mediumpurple1", "wheat", "seagreen3")

lo_groups = list(sf_36, bcm, cis, cesd, visual+all_symp,
                 somatomotor+all_symp, attention+all_symp,
                 limbic+all_symp, frontoparietal+all_symp,
                 default+all_symp)

names(lo_groups) <- c("SF36", "BCM", "CIS", "CESD", "Visual", 
                      "Somatomotor", "Attention", "Limbic",
                      "Frontoparietal", "Default")

#the thresholds
perc_nrs<-seq(0.1, 0.3, 0.05)

lo_all_comm_a1<-list()
lo_all_comm_th<-list()
lo_all_mod<-c()
lo_all_mod_names<-c()

for (nr in perc_nrs){
    
  #calculates sparse matris and corresponding rank matrix (with all max_ranks
  #being similar through scaling)
  
  temp_mean_a1<-top_rank(mean_a1, nr=nr)
  s_mean_a1<-temp_mean_a1[[1]]
  r_mean_a1<-temp_mean_a1[[2]]
  
  temp_mean_th<-top_rank(mean_th, nr=nr)
  s_mean_th<-temp_mean_th[[1]]
  r_mean_th<-temp_mean_th[[2]]
  
  temp_symp<-top_rank(mynetwork$graph, max_rank=max(r_mean_a1))
  s_symp<-temp_symp[[1]]
  r_symp<-temp_symp[[2]]
  
  temp_intcor_a1<-top_rank(cor.sign(myintcor_th, myintcor_th.p, nr), 
                           max_rank=max(r_mean_a1))
  s_intcor_a1<-temp_intcor_a1[[1]]
  r_intcor_a1<-temp_intcor_a1[[2]]
  
  temp_intcor_th<-top_rank(cor.sign(myintcor_th, myintcor_th.p, nr), 
                           max_rank=max(r_mean_a1))
  
  s_intcor_th<-temp_intcor_th[[1]]
  r_intcor_th<-temp_intcor_th[[2]]
  
  #set up all the matrices for both a1 and th, each with the selected values
  #and the rank values
  s_m_a1 <- matrix(0, nrow=total, ncol=total)
  s_m_a1[1:total_symp, (total_symp+1):total]<- s_intcor_a1
  s_m_a1[lower.tri(s_m_a1)] <- t(s_m_a1)[lower.tri(s_m_a1)]
  s_m_a1[1:total_symp, 1:total_symp]<- s_symp
  s_m_a1[(total_symp+1):total, (total_symp+1):total]<- s_mean_a1

  colnames(s_m_a1)<-lo_names
  rownames(s_m_a1)<-lo_names
  
  r_m_a1 <- matrix(0, nrow=total, ncol=total)
  r_m_a1[1:total_symp, (total_symp+1):total]<- r_intcor_a1
  r_m_a1[lower.tri(r_m_a1)] <- t(r_m_a1)[lower.tri(r_m_a1)]
  r_m_a1[1:total_symp, 1:total_symp]<- r_symp
  r_m_a1[(total_symp+1):total, (total_symp+1):total]<- r_mean_a1
  
  colnames(r_m_a1)<-lo_names
  rownames(r_m_a1)<-lo_names
  
  s_m_th <- matrix(0, nrow=total, ncol=total)
  s_m_th[1:total_symp, (total_symp+1):total]<- s_intcor_th
  s_m_th[lower.tri(s_m_th)] <- t(s_m_th)[lower.tri(s_m_th)]
  s_m_th[1:total_symp, 1:total_symp]<- s_symp
  s_m_th[(total_symp+1):total, (total_symp+1):total]<- s_mean_th
  
  colnames(s_m_th)<-lo_names
  rownames(s_m_th)<-lo_names
  
  r_m_th <- matrix(0, nrow=total, ncol=total)
  r_m_th[1:total_symp, (total_symp+1):total]<- r_intcor_th
  r_m_th[lower.tri(r_m_th)] <- t(r_m_th)[lower.tri(r_m_th)]
  r_m_th[1:total_symp, 1:total_symp]<- r_symp
  r_m_th[(total_symp+1):total, (total_symp+1):total]<- r_mean_th
  
  colnames(r_m_th)<-lo_names
  rownames(r_m_th)<-lo_names
  
  #make graph of ranked matrix
  r_graph_a1<-qgraph(r_m_a1, layout="spring", sampleSize = 78+28,
                     vsize=3, cut=0, maximum=.45, border.width=1.5, 
                     groups=lo_groups, color = graphcolours)
  r_graph_th<-qgraph(r_m_th, layout="spring", sampleSize = 78+28, 
                     vsize=3, cut=0, maximum=.45, border.width=1.5, 
                     groups=lo_groups, color = graphcolours)
  
  #delete isolates nodes
  r_igraph_a1<-as.igraph(r_graph_a1)
  isolated_a1 = which(degree(r_igraph_a1)==0)
  if (length(isolated_a1)>0){
    r_igraph_a1 <- delete.vertices(r_igraph_a1, isolated_a1)
    connected_graph_a1 <- r_m_a1[-isolated_a1, -isolated_a1]
  }else{
    connected_graph_a1 <- r_m_a1
  }
  
  #delete isolates nodes
  r_igraph_th<-as.igraph(r_graph_th)
  isolated_th = which(degree(r_igraph_th)==0)
  if (length(isolated_th)>0){
    r_igraph_th <- delete.vertices(r_igraph_th, isolated_th)
    connected_graph_th <- r_m_th[-isolated_th, -isolated_th]
  }else{
    connected_graph_th <- r_m_th
  }
  #save the graph of threshold 0.2 for network graph
  if(nr==0.2){
    graph_a1_0.2<-s_m_a1
    graph_th_0.2<-s_m_th
  }
  

  #number of nodes 
  all_n_a1=78+28-length(isolated_a1)
  all_n_th=78+28-length(isolated_th)

  
  #calculating the communities
  comm_a1<-multilevel.community(r_igraph_a1)
  comm_th<-multilevel.community(r_igraph_th)
  
  #extra function to ensure maximum modularity
  max_mod_a1<-max_mod(r_igraph_a1, comm_a1$membership)
  lo_comm_groups_a1<-max_mod_a1[[1]]
  mod_a1<-max_mod_a1[[2]]
  max_mod_th<-max_mod(r_igraph_th, comm_th$membership)
  lo_comm_groups_th<-max_mod_th[[1]]
  mod_th<-max_mod_th[[2]]
  
  #name list of communities
  names(lo_comm_groups_a1)=lo_group_names(length(lo_comm_groups_a1))
  names(lo_comm_groups_th)=lo_group_names(length(lo_comm_groups_th))
  
  #correct column number after correcting for deleted nodes
  lo_comm_groups_a1<-correct_col(lo_comm_groups_a1, isolated_a1)
  lo_comm_groups_th<-correct_col(lo_comm_groups_th, isolated_th)
  
  #append to list of all communities
  lo_all_comm_a1<-list.append(lo_all_comm_a1, lo_comm_groups_a1)
  lo_all_comm_th<-list.append(lo_all_comm_th, lo_comm_groups_th)
  
  #append to list of all modularities
  lo_all_mod<-c(lo_all_mod, c(mod_a1, mod_th))
  lo_all_mod_names<-c(lo_all_mod_names, c(paste0("alpha 1 p = ", nr), 
                                          paste0("theta p = ", nr)))
  
}
#name list of modularities  
names(lo_all_mod)<-lo_all_mod_names

#create list with communities that occur each iteration
all_lo_neighbours_a1<-constant_neighbours(lo_all_comm_a1, 3)
s_constant_communities_a1<-all_lo_neighbours_a1[[3]]

all_lo_neighbours_th<-constant_neighbours(lo_all_comm_th, 3)
s_constant_communities_th<-all_lo_neighbours_th[[3]]

#if we do not perform the leave one out validation
#create variable for each group and a 
#connected graph

if (bootstrap==FALSE){

 group1_a1<-s_constant_communities_a1[[1]]
 group2_a1<-s_constant_communities_a1[[2]]
 group3_a1<-s_constant_communities_a1[[3]]
 group4_a1<-s_constant_communities_a1[[4]]
 group5_a1<-s_constant_communities_a1[[5]]

 lo_cons_comm_groups_a1<-list(group1_a1, group2_a1, group3_a1, group4_a1, group5_a1)
 names(lo_cons_comm_groups_a1)<-list("group 1", "group 2", "group 3", "group 4", "group 5")
 col_row_num_a1<-sort(unlist(lo_cons_comm_groups_a1))
 connected_graph_a1_0.2<-graph_a1_0.2[col_row_num_a1, col_row_num_a1]

 
 lo_groups_a1<-scale_comm(lo_cons_comm_groups_a1)

 names(lo_groups_a1)<-names(lo_cons_comm_groups_a1)

 group1_th<-s_constant_communities_th[[1]]
 group2_th<-s_constant_communities_th[[2]]
 group3_th<-s_constant_communities_th[[3]]
 group4_th<-s_constant_communities_th[[4]]
 group5_th<-s_constant_communities_th[[5]]
 group6_th<-s_constant_communities_th[[6]]

 lo_cons_comm_groups_th<-list(group1_th, group2_th, group3_th, group4_th, group5_th, group6_th)
 names(lo_cons_comm_groups_th)<-list("group 1", "group 2", "group 3", "group 4", "group 5", "group 6")
 col_row_num_th<-sort(unlist(lo_cons_comm_groups_th))
 connected_graph_th_0.2<-graph_th_0.2[col_row_num_th, col_row_num_th]

 lo_cons_comm_list_th<-sort(unlist(lo_cons_comm_groups_th))
 lo_groups_th<-scale_comm(lo_cons_comm_groups_th)

 names(lo_groups_th)<-names(lo_cons_comm_groups_th)
}
