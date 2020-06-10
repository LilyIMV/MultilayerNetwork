library(qgraph)

#lists for naming and labeling
lo_groups = list(sf_36, bcm, cis, cesd, visual+all_symp,
                 somatomotor+all_symp, attention+all_symp,
                 limbic+all_symp, frontoparietal+all_symp,
                 default+all_symp)

names(lo_groups) <- c("SF36", "BCM", "CIS", "CESD", "Visual", 
                      "Somatomotor", "Attention", "Limbic",
                      "Frontoparietal", "Default")
graphcolours<- c("chartreuse4", "brown3", "lightblue", "lightsalmon", "cornflowerblue", 
                 "darkcyan","darkgoldenrod1", "mediumpurple1", "wheat", "seagreen3")

#symptom network graphs
qgraph(mynetwork$graph, layout = "circular", groups = list("SF36" = 1:8, "BCM"= 9:15, "CIS"=16:19, "CESD"=20:28 ), 
       color = c("chartreuse4", "brown3", "lightblue", "lightsalmon", "cornflowerblue"), theme="classic",
       filetype="png", filename="symptom_network_mln")

adj_mat_heat <- heatmap(mynetwork$graph, scale = "none",  
                        trace = "none", density.info = "none")

qgraph(mynetwork_all$graph, layout = "circular", groups = list("SF36" = 1:8, "BCM"= 9:15, "CIS"=16:19, "CESD"=20:28 ), 
       color = c("chartreuse4", "brown3", "lightblue", "lightsalmon", "cornflowerblue"), theme="classic",
       filetype="png", filename="symptom_network_all")

#Interlayer graphs
Q_1 <- qgraph(cormat_a1, vsize = 3, groups=lo_groups, legend=TRUE, layout="circle",
              color = graphcolours)
title("Correlations with alpha", line = 2.5)






adj_mat_heat <- heatmap.2(myintcor_a1, scale = "none", col = redgreen(100), 
                          trace = "none", density.info = "none")
title("Heatmap of correlations with theta", line = 2.5)

adj_mat_heat_s <- heatmap.2(s_myintcor_a1, scale = "none", col = redgreen(100),
                            trace = "none", density.info = "none")
title("Heatmap of significant correlations with theta", line = 2.5)


Q_1 <- qgraph(cormat_th, vsize = 3, groups=lo_groups, legend=TRUE, layout="circle",
              color = graphcolours)
title("Correlations with theta", line = 2.5)

Q_2 <- qgraph(s_cormat_th, vsize = 3, groups=lo_groups, legend=TRUE, layout="circle",
              color = graphcolours)
title("Significant correlations with theta", line = 2.5)

adj_mat_heat <- heatmap.2(myintcor_th, scale = "none", col = redgreen(100), 
                          trace = "none", density.info = "none")
title("Heatmap of correlations with theta", line = 2.5)

adj_mat_heat_s <- heatmap.2(s_myintcor_th, scale = "none", col = redgreen(100),
                            trace = "none", density.info = "none")
title("Heatmap of significant correlations with theta", line = 2.5)


#multilayer graphs

adj_mat_heat <- heatmap.2(supra_m_a1, scale = "none", col = redgreen(100), 
                          trace = "none", density.info = "none")
adj_mat_heat <- heatmap.2(mean_a1, scale = "none", col = redgreen(100), 
                          trace = "none", density.info = "none")
adj_mat_heat <- heatmap.2(supra_m_th, scale = "none", col = redgreen(100), 
                          trace = "none", density.info = "none")
adj_mat_heat <- heatmap.2(mean_th, scale = "none", col = redgreen(100), 
                          trace = "none", density.info = "none")

#communities

#groups in networks
qgraph(connected_graph_a1_0.2, filetype="png", filename="communities_a1",
       groups=lo_groups_a1, theme="classic", legend=TRUE, vsize=2,
       color = graphcolours[1:length(lo_groups_a1)])

qgraph(connected_graph_th_0.2,  filetype="png", filename="communities_th",
       groups=lo_groups_th, theme="classic", legend = TRUE, vsize=2,
       color = graphcolours[1:length(lo_groups_th)])

qgraph(boot_connected_graph_a1_0.2, filetype="png", filename="boot_communities_a1",
       groups =boot_lo_groups_a1, theme="classic", legend=TRUE, vsize=2,
       color = graphcolours[1:length(final_boot_communities_a1)])

qgraph(boot_connected_graph_th_0.2,  filetype="png", filename="boot_communities_th",
       groups=boot_lo_groups_th, theme="classic", legend = TRUE, vsize=2,
       color = graphcolours[1:length(final_boot_communities_th)])

#per group

names_boot_group1_a1<-naming(boot_group1_a1)
graph_boot_group1_a1<-qgraph(graph_a1_0.2[boot_group1_a1, boot_group1_a1], filetype="png", filename="boot_group1_a1",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group1_a1, 
                             vsize=3, color=s_colors(names_boot_group1_a1) )
names_boot_group2_a1<-naming(boot_group2_a1)
graph_boot_group2_a1<-qgraph(graph_a1_0.2[boot_group2_a1, boot_group2_a1], filetype="png", filename="boot_group2_a1",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group2_a1, 
                             vsize=3, color=s_colors(names_boot_group2_a1) )
names_boot_group3_a1<-naming(boot_group3_a1)
graph_boot_group3_a1<-qgraph(graph_a1_0.2[boot_group3_a1, boot_group3_a1], filetype="png", filename="boot_group3_a1",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group3_a1, 
                             vsize=3, color=s_colors(names_boot_group3_a1) )
names_boot_group4_a1<-naming(boot_group4_a1)
graph_boot_group4_a1<-qgraph(graph_a1_0.2[boot_group4_a1, boot_group4_a1], filetype="png", filename="boot_group4_a1",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group4_a1, 
                             vsize=3, color=s_colors(names_boot_group4_a1) )



names_boot_group1_th<-naming(boot_group1_th)
graph_boot_group1_th<-qgraph(graph_th_0.2[boot_group1_th, boot_group1_th], filetype="png", filename="boot_group1_th",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group1_th, 
                             vsize=3, color=s_colors(names_boot_group1_th) )
names_boot_group2_th<-naming(boot_group2_th)
graph_boot_group2_th<-qgraph(graph_th_0.2[boot_group2_th, boot_group2_th], filetype="png", filename="boot_group2_th",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group2_th, 
                             vsize=3, color=s_colors(names_boot_group2_th) )
names_boot_group3_th<-naming(boot_group3_th)
graph_boot_group3_th<-qgraph(graph_th_0.2[boot_group3_th, boot_group3_th], filetype="png", filename="boot_group3_th",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group3_th, 
                             vsize=3, color=s_colors(names_boot_group3_th) )
names_boot_group4_th<-naming(boot_group4_th)
graph_boot_group4_th<-qgraph(graph_th_0.2[boot_group4_th, boot_group4_th], filetype="png", filename="boot_group4_th",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group4_th, 
                             vsize=3, color=s_colors(names_boot_group4_th) )
names_boot_group5_th<-naming(boot_group5_th)
graph_boot_group5_th<-qgraph(graph_th_0.2[boot_group5_th, boot_group5_th], filetype="png", filename="boot_group5_th",
                             layout="spring", sampleSize = total, theme="classic", groups=names_boot_group5_th, 
                             vsize=3, color=s_colors(names_boot_group5_th) )




