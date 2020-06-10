
#rank_scale takes a matrix and the max_rank and outputs the
#matrix with scaled ranking as values, if max_rank = 0 the
#ranking will not be scaled

rank_scale <- function(M, max_rank){
  #number of rows and columns of matrix M
  num_row <- dim(M)[1]
  num_col <- dim(M)[2]
  
  #all values of the matrix in order
  all_values<-unique(sort(unlist(M), decreasing = TRUE))
  
  #takes only positive entries as value 0 will stay 0
  values<-all_values[which(all_values>0)]
  
  #ranks all values
  ranks<-sort(1:length(values), decreasing = TRUE)
  
  if (max_rank>0){
    #the max rank of original ranking
    temp_max_rank<-max(ranks)
    
    #the length of the steps between values, max rank is
    #decreased by one as the ranking will start at 1 and 
    #not 0
    steps<-(max_rank-1)/temp_max_rank
    
    #the new scaled ranking
    ranks<-sort(seq(1,new_max_rank ,steps), decreasing = TRUE) 
  }
  #ranking matrix (same size as M)
  R <- matrix(0, nrow=num_row, ncol=num_col)
  
  #for each value in M it looks up the corresponding
  #ranking values and puts this value in the ranking
  #matrix
  for(i in 1:num_row){
    for(j in 1:num_col){
      if(M[i,j] %in% values){
        pos<-which(values==M[i,j])
        rank<-round(ranks[pos])
        R[i,j]<-rank
        
      }
    }
  }
  #returns the ranking matrix
  return(R)
}

#top_rank takes a matrix, a threshold and max_rank and outputs
#a thresholded matrix and the corresponding (scaled) ranking matrix
top_rank <- function(M, nr=1, max_rank=0){
  
  #if the threshold is higher than one it creates a new thresholded
  #matrix
  if(nr<1){
  
  #number of nodes 
  num_nodes = dim(M)[1]
  
  #number of values in the matrix (interlayer correlations are 
  #thresholded using function cor.sign)
  num_val=num_nodes*num_nodes
  
  #a list of all values of M after threshold nr
  values=unique(sort(unlist(M), decreasing = TRUE)[1:round(num_val*nr)])
  
  #selected matrix S will contain all thresholded values
  S <- matrix(0, nrow=num_nodes, ncol=num_nodes)
  
  #if value in list, add value to new matrix S
  for(i in 1:num_nodes){
    for(j in 1:num_nodes){
      if(M[i,j] %in% values){
        S[i,j]<-M[i,j]
        
      }
    }
  }
  }else{
    
    #if the matrix does not have a threshold, the original matrix
    #M is the selected matrix S
    S<-M
  }
  
  #use rank scale to rank and potentially scale the matrix
  R <- rank_scale(S, max_rank)
  
  #outputs the selected and ranked matrix
  output<-list(S,R)
  return(output)
}

#cor.sign takes a correlation and p-values matrix and threshold nr
#and returns a matrix with the top nr% significant correlations
cor.sign <- function(C, P, nr){
  #number of values in matrix M
  num_val<-dim(C)[1]*dim(C)[2]
  
  #select the top p-values
  values<-unique(sort(unlist(P))[1:round(num_val*nr)])
  
  #select the biggest p-value after threshold
  value<-sort(values, decreasing = TRUE)[1]
  
  #make new matrix with correlations if p-value is smaller
  #after threshold
  M <- matrix(0, nrow=dim(C)[1], ncol=dim(C)[2])
  for(i in 1:dim(C)[1]){
    for(j in 1:dim(C)[2]){
      if(P[i,j]<value){
        M[i,j]<-C[i,j]
        
      }
    }
  }
  #returns matrix M based on thresholded p-values
  return(M)
}

#due to deleted vertices the col numbers vary
#based on the deleted node. This function corrects
#this en ensure all colnumbers contain the same
#node in each iteration

correct_col<-function(lo_comm, iso_nodes){
  for(i in 1:length(lo_comm)){
    group<-lo_comm[[i]]
    for (j in iso_nodes){
      group[group>=j]<-(group[group>=j]+1)
    }
    lo_comm[[i]]<-group
  }
  return(lo_comm)
}

#this function labels elements in the communities
naming<-function(group){
  
  temp_lst=list()
  names=c()
  for(i in 1:length(lo_groups)){
    subset<-intersect(unlist(lo_groups[i]), group)
    if(!is.na(subset[1]>0)){
      temp_vec=c()
      for (j in 1:length(subset)){
        pos<-which(group==subset[j])
        temp_vec<-c(temp_vec, pos)
      }
      temp_lst<-list.append(temp_lst, temp_vec)
      names<-c(names, names(lo_groups)[i])
    }
  }
  names(temp_lst)<-names
  print(temp_lst)
  
  return(temp_lst)
}

#ensures all colours are consistent 
s_colors <- function(list){
  all_names<-names(lo_groups)
  all_colors <- c("chartreuse4", "brown3", "lightblue", "lightsalmon", "cornflowerblue", 
                  "royalblue1","darkgoldenrod1", "mediumpurple1", "wheat", "seagreen3")
  colors<-c()
  for (i in names(list)){
    pos<-which(i==all_names)
    colors<-c(colors, all_colors[pos])
  }
  return(colors)
}

#assigns different groups to var group i for i=1,2,..,max
lo_group_names<-function(max){
  lo_names<-c()
  for(i in 1:max){
    name<-paste0("group ", i)
    lo_names<-c(lo_names, name)
  }
  return(lo_names)
}

#ensure that the max mod is reached by performing another check
max_mod<-function(G, start_membership){
  num_nod<-length(V(G))
  membership<-start_membership
  modularity<-modularity(G, membership)
  print(paste0("the start modularity is: ", modularity))
  old_modularity<-modularity-0.01
  #checks whether changing the membership of a node will increase the mod
  while(modularity>old_modularity){
    new_modularity<-modularity
    
    for (i in 1:num_nod){
      
      for (j in 1:num_nod){
        temp_membership<-membership
        temp_membership[i]<-temp_membership[j]
        temp_modularity <- modularity(G, temp_membership)
        
        if (temp_modularity>new_modularity){
          new_modularity<-temp_modularity
          old_group<-membership[i]
          membership<-temp_membership
          new_group<-membership[i]
          
        }
      }
    }
    old_modularity <- modularity
    modularity <- new_modularity
    
  }
  
  temp_lst<-unique(membership)
  
  old_modularity<-old_modularity-0.01
  #checks whether merging communities will increase the mod
  while(modularity>old_modularity){
    new_modularity<-modularity
    for (i in temp_lst){
      for (j in temp_lst){
        temp_membership<-membership
        temp_membership[temp_membership=i]<-temp_membership[temp_membership=j]
        temp_modularity <- modularity(G, temp_membership)
        
        if (temp_modularity>new_modularity){
          new_modularity<-temp_modularity
          old_group<-i
          membership<-temp_membership
          new_group<-j
        }
      }
    }
    old_modularity <- modularity
    modularity <- new_modularity
  }
  
  #returns a list with the communities as lists with community members
  new_lst<-list()
  for (i in temp_lst){
    new_sublst<-c(which(i==membership))
    new_lst<-list.append(new_lst, new_sublst)
    
  }
  print(paste0("the end modularity is: ", modularity))
  return(list(new_lst, modularity))
}

#checks which nodes are neighbours for each iteration
constant_neighbours<-function(lo_all_comm, min_comm_len=0){
  lo_neighbours<-list()
  iter_nrs<-length(lo_all_comm)
  #loop over all elements 
  for (i in 1:max(unlist(lo_all_comm[[1]]))){
    temp_list<-list()
    consistant<-NULL
    
    #loop over all iterations
    for (j in 1:iter_nrs){
      
      #loop over all community in that iteration
      for (k in 1:length(lo_all_comm[[j]])){
        
        #take the kth community
        community <- lo_all_comm[[j]][k][[1]]
        
        #if i in the list then it is appended in the temp list
        if (i %in% community){
          neighbours<-community
          temp_list<-list.append(temp_list,neighbours)}}
    }
    #if i is present in all iterations
    if(length(temp_list)==iter_nrs){ 
      
      #take the intercetion of all communities
      consistant<-intersect(temp_list[[1]], temp_list[[2]])
      
      for(l in 3:(length(temp_list))){
        consistant<-intersect(consistant, temp_list[[l]])
      }}
    #change the kth elem of the lo_neighbours to the consistant group
    #or NULL if k is not present in all iterations
    lo_neighbours[[i]]<-consistant
    
  }
  communities_stable<-unique(lo_neighbours)
  s_communities_stable<-list()
  for (i in communities_stable){
    if (length(i)>min_comm_len){
      s_communities_stable<-list.append(s_communities_stable, i)
    }
  }
  return(list(lo_neighbours, communities_stable, s_communities_stable))
}

#contructs co-membership matrix P by dividing co-membership
#with co-occurance, return all communities which occur in 
#the same community nr of time if they both occur
#in the graph

result_bootstrap<-function(lo_boot_comm, nr, min_mem){
  #set up all matrices
  M<-matrix(0, nrow=total, ncol=total)
  C<-matrix(0, nrow=total, ncol=total)
  P<-matrix(0, nrow=total, ncol=total)
  
  #for each iter takes the communities
  for (iter in 1:(num_entries+1)){
    communities<-lo_boot_comm[[iter]]
    all_nodes<-c()
    
    #for each community in list of communities
    for (c_index in 1:length(communities)){
      community<-communities[[c_index]]
      
      #for each node in th community
      for (node in community){
        all_nodes<-c(all_nodes, node)
        for(j in community){
          
          #adds 1 to all nodes in same community
          if (j!=node){
            M[node, j]<-M[node, j]+1 
          }
        }
      }
    }
    #adds 1 to all nodes that co-occured in the graph
    all_nodes<-unique(all_nodes)
    for (i_nodes in all_nodes){
      for(j_nodes in all_nodes){
        if (i_nodes!=j_nodes){
          C[i_nodes, j_nodes]<-C[i_nodes, j_nodes]+1
        }
      }
    }}
  
  
  lo_communities<-list()
  
  #selects groups where P_{ij} is bigger than nr
  for (i in 1:total){
    temp_list<-c(i)
    for(j in 1:total){
      if(C[i,j]>0){
        P[i,j]<-(M[i,j]/C[i,j])
      }
      if(P[i,j]>nr){
        temp_list<-c(temp_list, j)
      }
    }
    if (length(temp_list)>1){
      
      lo_communities<-list.append(lo_communities, sort(temp_list))
      
    }
    
  }
  #unique lo_communities
  lo_communities<-unique(lo_communities)
  t_lo_communities<-lo_communities
  length_old<-length(lo_communities)+1
  length_new<-length(lo_communities)
  
  #ensures all communities with an intersection are merged
  #and that all communities are at least min_mem long
  #and contains an symptom and brain node
  while(length_new<length_old&&length_new>0){
    length_old<-length_new
    t_lo_communities<-list()
    
    for (i in 1:length(lo_communities)){
      temp_vec<-c()
      t_comm_1<-lo_communities[[i]]
      
      for (j in 1:length(lo_communities)){
        t_comm_2<-lo_communities[[j]]
        if(length(intersect(t_comm_1, t_comm_2))>0){
          temp_vec<-union(temp_vec, t_comm_2)
        }
      }
      temp_vec<-sort(temp_vec)
      if(length(temp_vec)>=min_mem
         &&min(temp_vec)<=28
         &&max(temp_vec)>28){
        t_lo_communities<-list.append(t_lo_communities, temp_vec)
      }
    }
    lo_communities<-unique(t_lo_communities)
    length_new<-length(t_lo_communities)
  }
  
  return(list(lo_communities, P, M, C))
  
}
  

scale_comm<-function(lo_comm){
  lo_groups<-list()
  lo_comm_list<-sort(unlist(lo_comm))
  
  for (i in 1:length(lo_comm)){
    group<-lo_comm[i]
    pos<-which(lo_comm_list %in% group[[1]])
    print(pos)
    lo_groups[i]<-list(pos)
  }
  return(lo_groups)
}

