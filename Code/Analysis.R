library(here)
library(dplyr)
library(igraph)
library(ggraph)
library(igraph)
library(EconGeo)


# computations: dataframe to various matrix ####

# country - product matrix
data <- read.csv(file = here("Data/BACI/4-digit HS92 BACI.csv"),
                 colClasses = c("k4" = "character"))

length(unique(data$k4)) #1218

library(dplyr)
data <- data %>%
  select(!X)

library(EconGeo)
mat_cp <- get_matrix(data)

# RCA matrix
mrca <- location_quotient(mat_cp, binary = T)

# co-occurrence product - product matrix
co_oc_mat <- t(mrca) %*% mrca

quantile(co_oc_mat, probs = seq(0,1, 0.01))
hist(co_oc_mat) 

# compute proximities ####
num_goods <- ncol(mrca)
phi_matrix <- matrix(0, nrow = num_goods, ncol = num_goods)

for (i in 1:num_goods) {
  for (j in 1:num_goods) {
    if (i != j) {
      # Conditional probabilities
      P_RCAi_given_RCAj <- sum(mrca[, i] * mrca[, j]) / sum(mrca[, j])
      P_RCAj_given_RCAi <- sum(mrca[, i] * mrca[, j]) / sum(mrca[, i])
      
      # Proximity phi
      phi_matrix[i, j] <- min(P_RCAi_given_RCAj, P_RCAj_given_RCAi)
    } else {
      # Set diagonal to 1 (a good is fully proximate to itself)
      phi_matrix[i, j] <- 1
    }
  }
}

rownames(phi_matrix) <- colnames(mrca)
colnames(phi_matrix) <- colnames(mrca)

# proximity graph ####
library(igraph)

g <- graph.adjacency(phi_matrix, mode = "undirected", weighted = TRUE, 
                          diag = FALSE)

g 
# v1218 e702245

#degree distribution
deg <- degree(g, mode="all")
hist(deg)

el_g <- as_data_frame(g, what = "edges") # edge list with weights = proximity
summary(el_g$weight)


summary(E(g)$weight)
# 0.00885 0.09091 0.14815 0.16399 0.22222 0.82609 

# attributes ####

#size of trade per product
p_size <- data %>%
  group_by(k4)%>%
  summarise(tot_v= sum(v4))

#product classes ####
p_size_family <- p_size %>%
  rename(chr_k4 = k4) %>%
  mutate(
    family = case_when(
      grepl("^(0[1-5])", chr_k4) ~ "Animal & Animal Products",
      grepl("^(0[6-9]|1[0-5])", chr_k4) ~ "Vegetable Products",
      grepl("^(1[6-9]|2[0-4])", chr_k4) ~ "Foodstuffs",
      grepl("^(2[5-7])", chr_k4) ~ "Mineral Products",
      grepl("^(2[8-9]|3[0-8])", chr_k4) ~ "Chemicals & Allied Industries",
      grepl("^(39|40)", chr_k4) ~ "Plastics / Rubbers",
      grepl("^(4[1-3])", chr_k4) ~ "Raw Hides, Skins, Leather,\n& Furs",
      grepl("^(4[4-9])", chr_k4) ~ "Wood & Wood Products",
      grepl("^(5[0-9]|6[0-3])", chr_k4) ~ "Textiles",
      grepl("^(6[4-7])", chr_k4) ~ "Footwear / Headgear",
      grepl("^(6[8-9]|7[0-1])", chr_k4) ~ "Stone / Glass",
      grepl("^(7[2-9]|8[0-3])", chr_k4) ~ "Metals",
      grepl("^(8[4-5])", chr_k4) ~ "Machinery / Electrical",
      grepl("^(8[6-9])", chr_k4) ~ "Transportation",
      grepl("^(9[0-7])", chr_k4) ~ "Miscellaneous"
    )
  ) %>%
  rename(k4=chr_k4) 

sum(is.na(p_size_family$family)) #check

#01-05  Animal & Animal Products
#06-15  Vegetable Products
#16-24  Foodstuffs
#25-27  Mineral Products
#28-38  Chemicals & Allied Industries
#39-40  Plastics / Rubbers
#41-43  Raw Hides, Skins, Leather, & Furs
#44-49  Wood & Wood Products
#50-63  Textiles
#64-67  Footwear / Headgear
#68-71  Stone / Glass
#72-83  Metals
#84-85  Machinery / Electrical
#86-89  Transportation
#90-97  Miscellaneous


#attribute 1st level of disaggregation (family) classification
V(g)$class <- p_size_family$family[match(V(g)$name, p_size_family$k4)] 

#product description
p_code2 <- read.csv(file = here("Data/BACI/Description 4-digits traded products.csv"))

V(g)$description <- p_code2$common_description[match(V(g)$name, p_code2$code4digits)]

#trade size
V(g)$trade_size <- p_size_family$tot_v[match(V(g)$name, p_size_family$k4)]



# bipartite network (country - product family (1st level of disaggregation)  at which country has RCA) ####

# merge family to data to measure RCA at the product family level
library(data.table)
data2 <- as.data.table(data)
p_size_family <- as.data.table(p_size_family)
data2[, macrok := p_size_family[.SD, on = "k4", x.family]]

data_bipartite <- data2%>%
group_by(i, macrok) %>%             
  summarise(tot_v = sum(v4)) %>%
  ungroup()

# edges into a matrix
cmacrok_mat <- get_matrix(as.data.frame(data_bipartite))
# compute RCA to fill matrix with 0 and 1 (edges data)
# cmacrok_rca <- location_quotient(cmacrok_mat, binary = T)

# graph
bg <- graph_from_incidence_matrix(cmacrok_mat, weighted = TRUE)
bg # 240 nodes 3103 edges
table(V(bg)$type) #226 + 14
V(bg)$color <- c("orange","steel blue")[V(bg)$type+1]
V(bg)$shape <- c("circle", "square")[V(bg)$type+1]

plot(bg, vertex.label=NA, vertex.size=7, layout=layout_as_bipartite) 
# to many links, since this graph aims at explaing the structure of the data, 
#we can consider only a bunch of countries

cut_data_bipartite <- data_bipartite %>%
  filter(i %in% c("Italy", "USA", "Germany", "Japan", "Brazil", "India"))
cut_cmacrok_mat <- get_matrix(as.data.frame(cut_data_bipartite))

cut_bg <- graph_from_incidence_matrix(cut_cmacrok_mat, weighted = TRUE)
cut_bg # 240 nodes 3103 edges
table(V(cut_bg)$type) #226 + 14

# Define a 14-color palette


distinct_palette<- c(
  "Animal & Animal Products" = "mistyrose1",
  "Vegetable Products" = "darkgoldenrod4",
  "Foodstuffs" = "#A6D854",
  "Mineral Products" = "#E41A1C",
  "Chemicals & Allied Industries" = "#F781BF",
  "Plastics / Rubbers" = "deeppink",
  "Wood & Wood Products" = "darkorange",
  "Raw Hides, Skins, Leather,\n& Furs" = "gray48",
  "Textiles" = "darkblue",
  "Footwear / Headgear" = "green",
  "Stone / Glass" = "#FFFF33",
  "Metals" = "#8DA0CB",
  "Machinery / Electrical" = "darkslategray1",
  "Transportation" = "darkgreen",
  "Miscellaneous" = "darkmagenta"
)

# Assign these distinct colors to the vertices of type 1
V(cut_bg)$color <- ifelse(
  V(cut_bg)$type == 1,
  "lightblue",  
  "black" 
)
#labels
V(cut_bg)$label <- V(cut_bg)$name
V(cut_bg)$label.cex <-ifelse(
  V(cut_bg)$type == 0, 1.25, 1) 
V(cut_bg)$label.color <- "black"

#vertex shape
V(cut_bg)$shape <- if_else(V(cut_bg)$type == 0, "circle", "circle")


#weights to width
E(cut_bg)$width <- E(cut_bg)$weight/(max(E(cut_bg)$weight)/4)
#color
E(cut_bg)$color <- rgb(0, 0, 1, alpha = E(cut_bg)$weight/max(E(cut_bg)$weight))

# Set vertex size for type 0 nodes to 0 (to only display labels)
V(cut_bg)$size <- ifelse(V(cut_bg)$type == 0, 1, 15)  # Type 0 nodes will only show labels

# Layout adjustments
# layout <- layout_as_bipartite(cut_bg, hgap = 100, vgap = 1)
layout <- layout_as_bipartite(cut_bg)

# Apply the multiplier only to type 0 nodes' x-coordinates
# layout[V(cut_bg)$type == 0, 1] <- layout[V(cut_bg)$type == 0, 1] * 4
# layout[V(cut_bg)$type == 1, 1] <- layout[V(cut_bg)$type == 1, 1] *4

# Rotate graph
rotated_layout <- layout[,c(2, 1)]

#make the countries more distant
#how?

# Plot

png("Plots/Structure_of_BACI_dataset.png", width = 2400, height = 2400, res = 300)

# Plot
plot(
  cut_bg,
  layout = rotated_layout,
  vertex.label = V(cut_bg)$label,
  vertex.label.dist = ifelse(V(cut_bg)$type == 0, 3.35, 0),  # Position labels based on type
  vertex.label.degree = ifelse(V(cut_bg)$type == 0, 0, 0),  # Type 0 labels to the right, Type 1 labels to the left
  vertex.size = V(cut_bg)$size,  # Adjust vertex size
  vertex.color = V(cut_bg)$color,
  vertex.frame.color = "transparent")

 dev.off() #to close file and save


# proximity matrix heatmap ####

# Create heatmap with average linkage clustering

#reorder on average clustering order
row_hc <- hclust(dist(phi_matrix), method = "average")
col_hc <- hclust(dist(t(phi_matrix)), method = "average")

#ordered matrix
phi_matrix_ordered <- phi_matrix[row_hc$order, col_hc$order]

# Create the heatmap (without dendrograms)
library(viridis)
png("Plots/Proximity heatmap.png", width = 2400, height = 2400, res = 300)
heatmap(phi_matrix_ordered, Rowv= NA, Colv = NA, col = viridis(100),
        scale="none", margins=c(5,5), revC = T, labRow = "", labCol ="")
dev.off()
heatmap_to_save <- heatmap(phi_matrix_ordered, Rowv= NA, Colv = NA, col = viridis(100),
        scale="none", margins=c(5,5), revC = T, labRow = "", labCol ="")

# density plot: distribution proximity ####
library(ggplot2)

density_prox<- ggplot(el_g, aes(x = log(weight))) +
  geom_density(color = "darkblue",
               linewidth=2,
               adjust=3) +
  # scale_y_continuous(expand = c(0, 0), 
  #                    limits = c(0, 0.7)) +
  labs(title = "",
       y = "Probability Density",
       x = "Log proximity (Weights)") +  # Labels for the plot
  theme_bw() + 
  theme(
    axis.title.y = element_text(size = 15,color = "black" ),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.x = element_text(size = 15,color = "black" ),
    axis.text.x = element_text(size = 12, color = "black"),
    plot.title = element_text(hjust = 0, 
                              size = 12)
  )
ggsave(plot=density_prox, filename = "Plots/Proximity distribution.png", 
       width = 1500, 
       height = 1000, 
       dpi = 300, units = "px")

#log normal ditribution
quantile(el_g$weight, probs = c(.05, .32,.65)) 
#distribution of proximity almost identical to the one in HH 2007.

summary(el_g$weight)

# visualization of the product space network ####

#maximum spanning three (skeleton of the network)
# create mst
mst <- mst(g, weights = -E(g)$weight)

simple_mst <- simplify(mst, remove.multiple = TRUE, remove.loops = TRUE) #evertything ok
#adjust layout
# layout_mst <- layout_with_lgl(mst) #lgl for large network
# layout_mst[, 1] <- layout_mst[, 1] * 800 
# layout_mst[, 2] <- layout_mst[, 2] * 1
#fix layout so it does not change, save it
# saveRDS(layout_mst, "Other/layout_mst.rds")
layout_mst <- readRDS("Other/layout_mst.rds")


# print(mst)
# png("Plots/MST.png", width = 2400, height = 2400, res = 300)
plot(mst, layout=layout_mst,
     vertex.label = NA,       # Remove vertex labels
     edge.label = NA, vertex.size=1.4, edge.width=0.2,
     vertex.frame.color="transparent",
     vertex.color="red", asp=0.5, edge.color= "black")
# dev.off()


# add other links (so that avg deg = 4 )
n_nodes <- vcount(mst)

target_links <- 2 * n_nodes

# Sort edges by weight to identify strongest links
sorted_edges <- E(g)[order(-E(g)$weight)]

# Add edges to the MST until reaching the target number of links

# Extract edges from the original graph 'g' and MST
mst_edges <- igraph::as_data_frame(mst, what = "edges")
original_edges <- igraph::as_data_frame(g, what = "edges")


# edges in the original graph but not in the MST
extra_edges <- original_edges[!(paste(original_edges$from, original_edges$to) %in% 
                                  paste(mst_edges$from, mst_edges$to)), ]

num_nodes <- vcount(mst)
desired_links <- 2 * num_nodes  # Average degree = 4
additional_links_needed <- desired_links - nrow(mst_edges) #links to add

# Sort extra edges by weight in descending order
extra_edges <- extra_edges[order(extra_edges$weight, decreasing = TRUE), ]

# Select the top edges to meet the desired number of links
selected_edges <- extra_edges[1:additional_links_needed, ]

# Add the selected edges to the MST
extended_graph <- add_edges(
  mst, 
  c(t(as.matrix(selected_edges[, c("from", "to")]))), 
  attr = list(weight = selected_edges$weight)
)

simple_extendedg <- simplify(extended_graph, remove.multiple = TRUE, remove.loops = TRUE) #evertything ok
ecount(simple_extendedg)
quantile(E(extended_graph)$weight) #0.22 is the proximity cutoff

final_graph <- extended_graph

#plot final graph
# png("Plots/MST with all the edges.png", width = 2400, height = 2400, res = 300)
plot(
  final_graph,
  layout=layout_mst, #maintain layout 
  vertex.label = NA,    
  edge.label = NA, vertex.size=1.2, edge.width=0.2,
  vertex.frame.color="transparent",
  vertex.color="red", asp=0.5, edge.color= "black")
# dev.off()


#colored visual

#set layout
# layout2 <- layout_with_lgl(final_graph)
# layout2[, 1] <- layout2[, 1] * 2
# layout2[, 2] <- layout2[, 2] * 1
#save layout
# saveRDS(layout2, "Other/layout_coordinates.rds")
layout2 <- readRDS("Other/layout_coordinates.rds")

#quantiles
volume_quantiles <- quantile(V(final_graph)$trade_size, probs = seq(0, 1, 0.1))
decile_labels <- sapply(volume_quantiles, function(x) {
  formatted <- format(x, scientific = TRUE, digits = 3)
  gsub("e\\+?", " x 10^", formatted)
})
decile_labels
  
#plot
library(ggraph)
ps_network <- ggraph(final_graph, layout = layout2) + 
  geom_edge_link(color = "grey") +
  geom_node_point(aes(color = V(final_graph)$class, 
                      size = V(final_graph)$trade_size), 
                  alpha = 0.8,
                  stroke = 0.5) +
  scale_size_continuous(
    name = "Trade Volume\n(thousand USD)",
    breaks = seq(volume_quantiles[2], max(V(final_graph)$trade_size), length.out = 10),
    labels = decile_labels[-1],
    range = c(1, 10)
  ) + 
  scale_color_manual(values = distinct_palette,
                     name = "Product classification\n(1st level of disaggreation)",
                     guide = guide_legend(override.aes = list(size = 6,
                                                              stroke = .5))) + 
  theme_void() +
  theme(
    legend.position = "right",          # Keeps the legend on the right
    legend.margin = margin(-10, 20, 15, 0), # Adds margin on the left of the legend
    legend.box.margin = margin(0, 0, 0, -30) # Moves the legend box closer to the plot
  )

ggsave(plot = ps_network,
  filename = "Plots/Product space.png", 
       width = 3200, 
       height = 2400, 
       dpi = 300, units = "px")


# analysis product space network ####

# density
density_g<- edge_density(g) #0.9475034
density_g #almost complete graph, because there is value of proximity equals to 0
100*sum(phi_matrix == 0)/sum(!phi_matrix==1) 
#77816 proximities=0
#only 5.24% of all the possible pair of products have proximity=0, are not connected

density_finalgraph<- edge_density(final_graph)
density_finalgraph #very sparse, because of proximity cutoff

#degree distribution
deg <- degree(g, mode = "all")
mean(deg) #1153.112
deg_data <- data.frame(
  p = names(deg),
  Degree = deg,
  row.names = NULL
)
my_theme <- 
  theme_bw()

summary(deg)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 571    1146    1181    1153    1198    1217 
deg_plot <- ggplot(deg_data, aes(x = Degree)) +
  ylab("Probability Density") +
  geom_density(linewidth=1,
               hdjust=3, color="#5ec962")+
  my_theme

#strength distribution
weighted_degree <- strength(g, mode = "all", weights = E(g)$weight)
wd_data <- data.frame(
  p = names(weighted_degree),
  Strength = weighted_degree,
  row.names = NULL
)
summary(weighted_degree) # left- skewed
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 31.77  159.10  194.86  189.10  227.63  304.96 
strength_plot <- ggplot(wd_data, aes(x = Strength)) +
  geom_density(linewidth=1,
               hdjust=3, color="#440154")+
  ylab("")+
  my_theme

#combine Plots
if(!require(patchwork)) install.packages("patchwork")
library(patchwork)

p_deg_str <- (deg_plot + strength_plot) +
  plot_annotation(tag_levels = "A")

ggsave(plot = p_deg_str,
       filename = "Plots/Degree and strength frequency.png", 
       width = 1500, 
       height = 800, 
       dpi = 300, units = "px")


# identify clusters of products (different methods) 

# Louvain 
community_louvain <- cluster_louvain(g)
modularity(community_louvain) #0.09790015

# Edge Betweenness
# community_edge_betweenness <- cluster_edge_betweenness(g)
# modularity(community_edge_betweenness) #does not work

# Infomap method
community_infomap <- cluster_infomap(g)
modularity(community_infomap) #0

# Fast Greedy
community_fast_greedy <- cluster_fast_greedy(g)
modularity(community_fast_greedy) #0.09401737
# very weak community structure

#same method applied to graph with cutoff of proximity (final_graph)
fg_community_louvain <- cluster_louvain(final_graph)
modularity(fg_community_louvain)  #0.7839194

fg_community_edge_betweenness <- cluster_edge_betweenness(final_graph)
modularity(fg_community_edge_betweenness) #0.8326103

fg_community_infomap <- cluster_infomap(final_graph)
modularity(fg_community_infomap) #0.7345297

fg_community_fast_greedy <- cluster_fast_greedy(final_graph)
modularity(fg_community_fast_greedy) #0.7521198

#analyze clusters
clusters <- membership(fg_community_louvain)
cluster_data <- data.frame(
  p = names(clusters),
  cluster = clusters,
  row.names = NULL
)
library(dplyr)
gr_cluster_data <- cluster_data %>%
  group_by(cluster)

gr_cluster_data <- gr_cluster_data %>%
  left_join(p_size_family %>% select(k4, family), by = c("p" = "k4"))

#percentage of families within the same cluster
perc_cluster <-  gr_cluster_data %>%
  group_by(cluster, family) %>% 
  summarise(n_pf= n(), .groups = "drop") %>%  #number of product of a family per cluster
  group_by(cluster) %>%
  mutate(perc_f = (n_pf / sum(n_pf)) * 100) %>% 
  ungroup() %>%
  group_by(cluster)%>%
  mutate(cluster_size = sum(n_pf)) %>%
  ungroup() %>%
  group_by(family) %>%
  mutate(n_occ_btw_cluster= n()) %>%
  ungroup() %>%
  mutate(perc_f_x_cl_size = perc_f*cluster_size) %>%
  ungroup() %>% 
  group_by(cluster) %>%
  mutate(cl_diversity= n_distinct(family))
  

family_cl_presence <- perc_cluster %>%
  group_by(family) %>%
  summarise(mean_presence = mean(perc_f))

plot_cluster_size_div <- ggplot(data = perc_cluster,
       aes(x=cluster_size, 
           y=cl_diversity)) +
  geom_point() +
  geom_smooth(method = "lm")+
  theme_bw() +
  xlab("Cluster size") +
  ylab("Cluster diversity")
cor.test(perc_cluster$cluster_size, perc_cluster$cl_diversity)
#0.8675846 p-value < 2.2e-16
#diversity of clusters correlates with size

ggsave(plot=plot_cluster_size_div, filename = "Plots/Cluster size and diversity correlation.png",
       dpi = 300, height = 800, width = 1200, units = "px")


# homophily test ####
random_graph_g <- erdos.renyi.game(vcount(g), p = 0.05, directed = FALSE)

# assign weights between 0 and 1
E(random_graph_g)$weight <- runif(ecount(random_graph_g))


#homophily test (observed edge weights vs random graph weights)
t_test_result <- t.test(E(random_graph_g)$weight, E(final_graph)$weight)
t_test_result # p-value < 2.2e-16: observed proximity (edge weight) between
# connected products is significantly higher than what would be expected by chance, 
# suggesting homophily
# BUT does testing homophily makes sense? 
# Homophily is the tendency of nodes with similar property to connect more frequently 
# than dissimilar ones. So, considering weights, it would be the tendency of products 
# with similar average proximity (weights) to connect to each other more than the dissimilar ones.
# Similar average proximity does not actually give useful insights about a product.
#Maybe it is better to homophily with other characteristics (ubiquity maybe)


# product class centrality ####

#(what goods are in a dense part of the forest, and which are on the
# periphery by simply adding the row for that product in the matrix of proximities) (HK 2006)

paths <- rowSums(phi_matrix)

paths_df <- data.frame(
  product = names(paths),  
  paths = paths,
  norm_paths= paths/length(paths))

#add centrality attribute (product level)
V(g)$centrality <- paths_df$paths[match(V(g)$name,paths_df$product)]
V(g)$norm_centrality <- paths_df$norm_paths[match(V(g)$name,paths_df$product)]

summary(V(g)$centrality)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 32.77  160.10  195.86  190.10  228.63  305.96 

sum_p_centrality <- data.frame(
  Stat=names(summary(V(g)$centrality)),
  Values=as.numeric(summary(V(g)$centrality))
)

summary(V(g)$norm_centrality)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 0.02691 0.13145 0.16081 0.15608 0.18771 0.25119 
sum_p_norm_centrality <- data.frame(
  Stat=names(summary(V(g)$norm_centrality)),
  Values=as.numeric(summary(V(g)$norm_centrality))
)

centrality_plot <- 
  ggplot(paths_df, aes(x =paths)) +
  ylab("Probability Density") +
  xlab("Centrality")+
  geom_density(linewidth=1, color="#5ec962")+
  my_theme


# quartile of centrality(to see the positioning  in the viz)
centrality_quartiles <- quantile(V(g)$centrality, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
V(g)$centrality_quartile <- cut(
  V(g)$centrality,
  breaks = centrality_quartiles,
  labels = c("1st Quartile", "2nd Quartile", "3rd Quartile", "4th Quartile"),
  include.lowest = TRUE
)
# re-run from line 309 to line 371 (to upload sub-graph for viz)
ctr_network <- ggraph(final_graph, layout = layout2) + 
  geom_edge_link(color = "grey") +
  geom_node_point(aes(color = V(final_graph)$centrality_quartile, 
                      size = V(final_graph)$trade_size), 
                  alpha = 0.8,
                  stroke = 0.5) +
  scale_size_continuous(
    name = "Trade Volume (thousand USD)",
    breaks = seq(volume_quantiles[2], max(V(final_graph)$trade_size), length.out = 10),
    labels = decile_labels[-1],
    range = c(1, 10)
  ) + 
  scale_color_manual(values = c("red", "blue", "green", "orange"),
                     name = "Product Centrality",
                     guide = guide_legend(override.aes = list(size = 6,
                                                              stroke = .5))) + 
  theme_void() + 
  theme(legend.position = "right", 
        legend.box.margin = margin(0, 0, 0, -30),
        legend.margin = margin(0, 20, , 0),)

ggsave(plot = ctr_network,
       filename = "Plots/centrality network.png", 
       width = 3200, 
       height = 2400, 
       dpi = 300, units = "px")



#dataframe centrality (code, description, path)
paths_descr_df <- data.frame(
  hs92 = V(g)$name,  
  Description = V(g)$description,
  Classification = V(g)$class,
  Paths = round(V(g)$centrality, digits = 1),
  norm_paths =  round(V(g)$norm_centrality, digits = 3)
  )

quartiles_paths <- quantile(paths_descr_df$Paths, probs = seq(0,1,0.25))

paths_descr_df <- paths_descr_df %>%
  mutate(quartile= case_when(Paths<=quartiles_paths[2] ~ "Bottom quartile",
                             Paths>=quartiles_paths[4] ~ "Top quartile" ))

library(tidyr)
library(dplyr)
gr_q_comp <- paths_descr_df %>%
  filter(!is.na(quartile)) %>%
  group_by(quartile)%>%
  count(Classification) %>%              
  summarise(percent = round(n / sum(n) * 100, digits = 1), Classification) %>%
  pivot_wider(names_from = quartile, values_from = percent)
#to be pointed out: 
# - machinery is 4 times more present in the top quartile than in the bottom one (5%-19%)
# - vegetable products occupy only the 2% of the cental part of the network, while occupy the 10 % of the least dense quartile (periphery)
# - mineral products occupy 10% of the periphery and 1.6% of the core

#table Composition of the densest and least dense part of the network
library(ggplot2)
library(ggpubr)
gr_q_comp_tb <- ggtexttable(gr_q_comp, theme = ttheme("light"), rows = NULL) %>%
  tab_add_footnote(text = "Percentage of products classes by quartile",
                face = "bold", size = 8)

ggsave("Plots/Densest and least dense quartiles.png", gr_q_comp_tb, width = 5, height = 5, dpi = 300)
# title = "Composition of the densest and least dense part of the network"
# Description of table "Percentage of products classes in the top and in the bottom quartile of the density"
 
# avg centrality by classification
avg_ctr_df <- paths_descr_df %>%
  group_by(Classification) %>%
  summarise("Average Centrality" = round(mean(Paths), digits = 1)
            ) %>%
  arrange(desc(`Average Centrality`))
#to be pointed out:
# - plastic/rubbers and machinery at the core of the network
# - mineral products and vegetables at the periphery
avg_ctr_tb <- ggtexttable(avg_ctr_df, theme = ttheme("light"), rows = NULL)

ggsave("Plots/Average centrality by product class.png", avg_ctr_tb, width = 4.5, height = 5, dpi = 300)

class_centrality <- (avg_ctr_tb +gr_q_comp_tb ) +
  plot_annotation(tag_levels = "A")

ggsave(plot = class_centrality,
       filename = "Plots/Class centrality table.png", 
       width = 3450, 
       height = 1500, 
       dpi = 300, units = "px")

# country's  average centrality ####

c_centrality <- lapply(rownames(mrca), function(country) {

    V(g)$country_rca <- mrca[rownames(mrca) == country, ]
  
  # Compute the average centrality for nodes where country_rca == 1
  avg_centrality <- mean(V(g)$centrality[V(g)$country_rca == 1], na.rm = TRUE)
  
  # Compute the average normalized centrality for nodes where country_rca == 1
  avg_norm_centrality <- mean(V(g)$norm_centrality[V(g)$country_rca == 1], na.rm = TRUE)
  
  list(
    country = country,
    average_centrality_country = avg_centrality,
    average_norm_centrality_country = avg_norm_centrality
  )
})

# into a dataframe
c_centrality_df <- do.call(rbind, lapply(c_centrality, as.data.frame))
summary(c_centrality_df$average_norm_centrality_country) #does not depend on network size
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 0.1034  0.1431  0.1563  0.1537  0.1657  0.1844 
summary(c_centrality_df$average_centrality_country)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 125.9   174.3   190.3   187.3   201.8   224.7 


# italy's network positioning ####

# select product where Italy has RCA
V(g)$ita_rca <- mrca[rownames(mrca)=="Italy", ]  #obtain 0-1 vector
average_centrality_Italy <- mean(V(g)$centrality[V(g)$ita_rca == 1])

# Italy
# 216.8520 avg_centr
# 0.178039 norm_avg_centr , above the 4th quartile,
# italy is in the 25% best positioned country in the product space

#centrality of products in which Italy has rca
italy_export<- data.frame(
  ita_rca = V(g)$ita_rca,
  description = V(g)$description,
  class = V(g)$class,
  centrality = V(g)$centrality,
  norm_centrality = V(g)$norm_centrality
) %>%
  filter(ita_rca == 1)

#composition of Italy's export
comp_italy_export <- italy_export %>%
  group_by(class) %>%
  summarise(perc_class = round(100*n()/nrow(italy_export), digits = 1)) %>%
  arrange(-perc_class)

#plot
library(ggplot2)
library(dplyr)

plot_comp_italy_export <- ggplot(comp_italy_export, aes(x = reorder(class, perc_class), y = perc_class)) +
  geom_bar(stat = "identity", fill = "skyblue") +  
  coord_flip() +
  labs(
    title = "Contribution of product classes to Italian exports",
    x = "",
    y = "Contribution to Italian exports (%)"
  ) +
  scale_y_continuous(expand = c(0, 0), 
                     limits = c(0, max(comp_italy_export$perc_class) * 1.05)) +
  theme_bw() +
  theme(
    axis.text.y = element_text(size = 8,color = "black" ),
    axis.text.x = element_text(size = 8),
    plot.title = element_text(hjust = 0, 
                              size = 12)
  )

#to be pointed out: textiles, machinery and electric dominate

ggsave(plot=plot_comp_italy_export, filename = "Plots/Composition of Italy's export.png",
       dpi = 300, height = 1000, width = 1800, units = "px")

#Italy's specialization opportunities ####

#select product with a proximity equal or lower than given value to the product where Italy has RCA

# Simulated diffusion in which we allow Italy to develop RCA
# in all products such that the proximity to them is equal or larger than a given value

product <- colnames(mrca)[as.numeric(V(g)$ita_rca)==1]

# proximity>=0.55
# 1 step
V(g)$prox_ita_.55_1 <- 0 
 for (prod in product) {
   v <- phi_matrix[, colnames(phi_matrix)==prod]
   v <- v[order(v, decreasing = T)]
   label <- names(v)[v >= .55 & v!=1] # given value of proximity 
   V(g)$prox_ita_.55_1[V(g)$name %in% label & 
                         !(V(g)$name %in% product)]<-1
 }
sum(V(g)$prox_ita_.55_1) #71

a <- V(g)$name[V(g)$prox_ita_.65_2==1]
a[a %in% product] #to verify everything right

# proximity>=0.55
# 2 step 
product_.55_1 <- V(g)$name[V(g)$prox_ita_.55_1==1]
V(g)$prox_ita_.55_2 <- 0 
for (prod in product_.55_1) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .55 & v!=1] # given value of proximity 
  V(g)$prox_ita_.55_2[V(g)$name %in% label& 
                        !(V(g)$name %in% product_.55_1) &
                        !(V(g)$name %in% product )]<-1
}
sum(V(g)$prox_ita_.55_2) #27

# proximity>=0.55
# 3 step 
product_.55_2 <- V(g)$name[V(g)$prox_ita_.55_2==1]
V(g)$prox_ita_.55_3 <- 0 
for (prod in product_.55_2) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .55 & v!=1] # given value of proximity 
  V(g)$prox_ita_.55_3[V(g)$name %in% label& 
                        !(V(g)$name %in% product_.55_1) &
                        !(V(g)$name %in% product) &
                        !(V(g)$name %in% product_.55_2)]<-1
}
sum(V(g)$prox_ita_.55_3) #3

# proximity>=0.55
# 4 step 
product_.55_3 <- V(g)$name[V(g)$prox_ita_.55_3==1]
V(g)$prox_ita_.55_4 <- 0 
for (prod in product_.55_3) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .55 & v!=1] # given value of proximity 
  V(g)$prox_ita_.55_4[V(g)$name %in% label& 
                        !(V(g)$name %in% product_.55_1) &
                        !(V(g)$name %in% product) &
                        !(V(g)$name %in% product_.55_2) &
                        !(V(g)$name %in% product_.55_3)]<-1
}
sum(V(g)$prox_ita_.55_4) #0



# proximity>=0.60
# 1 step
V(g)$prox_ita_.60_1 <- 0
for (prod in product) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .60 & v!=1] # given value of proximity 
  V(g)$prox_ita_.60_1[V(g)$name %in% label& 
                        !(V(g)$name %in% product)]<-1
}
sum(V(g)$prox_ita_.60_1) #28

# proximity>=0.60
# 2 step
product_.60_1 <- V(g)$name[V(g)$prox_ita_.60_1==1]
V(g)$prox_ita_.60_2 <- 0 
for (prod in product_.60_1) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .60 & v!=1] # given value of proximity 
  V(g)$prox_ita_.60_2[V(g)$name %in% label & 
                        !(V(g)$name %in% product_.60_1) &
                        !(V(g)$name %in% product)] <- 1
}
sum(V(g)$prox_ita_.60_2) #5

# proximity>=0.60
# 3 step 
product_.60_2 <- V(g)$name[V(g)$prox_ita_.60_2==1]
V(g)$prox_ita_.60_3 <- 0 
for (prod in product_.60_2) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .60 & v!=1] # given value of proximity 
  V(g)$prox_ita_.60_3[V(g)$name %in% label & 
                        !(V(g)$name %in% product_.60_1) &
                        !(V(g)$name %in% product) &
                        !(V(g)$name %in% product_.60_2)] <- 1
}
sum(V(g)$prox_ita_.60_3) #1

# proximity>=0.60
# 4 step 
product_.60_3 <- V(g)$name[V(g)$prox_ita_.60_3==1]
V(g)$prox_ita_.60_4 <- 0 
for (prod in product_.60_3) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .60 & v!=1] # given value of proximity 
  V(g)$prox_ita_.60_4[V(g)$name %in% label & 
                        !(V(g)$name %in% product_.60_1) &
                        !(V(g)$name %in% product) &
                        !(V(g)$name %in% product_.60_2) &
                        !(V(g)$name %in% product_.60_3)] <- 1
}
sum(V(g)$prox_ita_.60_4) #0



# proximity>=0.65
# step 1
V(g)$prox_ita_.65_1 <- 0
for (prod in product) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .65 & v!=1] # given value of proximity 
  V(g)$prox_ita_.65_1[V(g)$name %in% label& 
                        !(V(g)$name %in% product)]<-1
}
sum(V(g)$prox_ita_.65_1) #13

# proximity>=0.65
# step 2
product_.65_1 <- V(g)$name[V(g)$prox_ita_.65_1==1]
V(g)$prox_ita_.65_2 <- 0 
for (prod in product_.65_1) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .65 & v!=1] # given value of proximity 
  V(g)$prox_ita_.65_2[V(g)$name %in% label & 
                        !(V(g)$name %in% product_.65_1) &
                        !(V(g)$name %in% product)] <- 1
}
sum(V(g)$prox_ita_.65_2) #1
V(g)$centrality[V(g)$prox_ita_.65_2==1]

# proximity>=0.65
# step 3
product_.65_2 <- V(g)$name[V(g)$prox_ita_.65_2==1]
V(g)$prox_ita_.65_3 <- 0 
for (prod in product_.65_2) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .65 & v!=1] # given value of proximity 
  V(g)$prox_ita_.65_3[V(g)$name %in% label & 
                        !(V(g)$name %in% product_.65_1) &
                        !(V(g)$name %in% product) &
                        !(V(g)$name %in% product_.65_2)] <- 1
}
sum(V(g)$prox_ita_.65_3) #0


# proximity>=0.65
# step 4
product_.65_3 <- V(g)$name[V(g)$prox_ita_.65_3==1]
V(g)$prox_ita_.65_4 <- 0 
for (prod in product_.65_3) {
  v <- phi_matrix[, colnames(phi_matrix)==prod]
  v <- v[order(v, decreasing = T)]
  label <- names(v)[v >= .65 & v!=1] # given value of proximity 
  V(g)$prox_ita_.65_4[V(g)$name %in% label & 
                        !(V(g)$name %in% product_.65_1) &
                        !(V(g)$name %in% product) &
                        !(V(g)$name %in% product_.65_2) &
                        !(V(g)$name %in% product_.65_3)] <- 1
}
sum(V(g)$prox_ita_.65_4) #0


# visualization of Italy's product space  ####

V(final_graph)$ita_rca <- mrca[rownames(mrca)=="Italy", ]  #obtain 0-1 vector

library(ggraph)
library(igraph)
ita_ps_network <- ggraph(final_graph, layout = layout2) + 
  geom_edge_link(color = "grey") +
  geom_node_point(
    stroke = 0.5, 
    aes(
    color = ifelse(
      V(final_graph)$ita_rca == 0, "no ita",
                   V(final_graph)$class
      ),
    size = V(final_graph)$trade_size / max(V(final_graph)$trade_size),
    order = V(final_graph)$ita_rca,
    alpha = ifelse(
      V(final_graph)$ita_rca == 0, 0.8, 1
      )
    )
    ) +
  scale_size_continuous(
    name = "Trade Volume (thousand USD)",
    breaks = seq(volume_quantiles[2], max(V(final_graph)$trade_size), length.out = 10),
    labels = decile_labels[-1],
    range = c(1, 10)
  ) + 
  scale_color_manual(
    values = c(
      distinct_palette, "no ita"="gray47"
      ),
    name = "Product classification\n(1st level of disaggreation)",
    breaks = setdiff(names(distinct_palette), "no ita"),
    guide = guide_legend(
      override.aes = list(size = 6, stroke = .5)
                       )
    ) + 
  theme_void() + 
  theme(legend.position = "right")+
  guides(alpha= "none") +
  theme(legend.position = "right", 
        legend.box.margin = margin(0, 0, 0, -30),
        legend.margin = margin(0, 20, , 0),)


ggsave(plot = ita_ps_network,
       filename = "Plots/Italy product space.png", 
       width = 3200, 
       height = 2400, 
       dpi = 300, units = "px")


# visualization of Italy iterated diffusion ####

#re-run from line 309 to line 371 (to upload network for viz)

#graph diffusion with proximity>=0.55
# (colors by iteration step)
ita_diff_.55 <- ggraph(final_graph, layout = layout2) + 
  geom_edge_link(color = "grey") +
  geom_node_point(
    stroke = 0.5,
    aes(
      color = ifelse(
        V(final_graph)$prox_ita_.55_1 == 1, "1",  # Green for prox_ita_.55_1 == 1
        ifelse(
          V(final_graph)$prox_ita_.55_2 == 1, "2",  # Yellow for prox_ita_.55_2 == 1
          ifelse(
            V(final_graph)$prox_ita_.55_3 == 1, "3",  # Orange for prox_ita_.55_3 == 1
            ifelse(
              V(final_graph)$prox_ita_.55_4 == 1, "4",  # Orangered for prox_ita_.55_4 == 1
              ifelse(
                V(final_graph)$ita_rca == 1, "0",  # Black for ita_rca == 1
                "gray47"  # Gray for all other nodes
              )
            )
          )
        )
      ),
      size = V(final_graph)$trade_size / max(V(final_graph)$trade_size),
      alpha = ifelse(
        V(final_graph)$prox_ita_.55_1 == 1 | 
          V(final_graph)$prox_ita_.55_2 == 1 |
          V(final_graph)$prox_ita_.55_3 == 1 |
          V(final_graph)$prox_ita_.55_4 == 1, 1, 
        ifelse(
          V(final_graph)$ita_rca == 1, 1, 0.8 
        )
      )
    )
  ) +
  scale_color_manual(
    values = c("0" = "gray22", "1" = "green2",
               "2" = "gold2", "3" = "darkorange3", 
               "4" = "firebrick", "gray47" = "gray47"),
    name = "Node Classification"
  ) +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 20, hjust = .5)
  ) +
  scale_size_continuous(
    name = "Trade Volume (thousand USD)",
    breaks = seq(volume_quantiles[2], max(V(final_graph)$trade_size), length.out = 10),
    labels = decile_labels[-1],
    range = c(1, 10)
  ) +
  guides(alpha = "none") +
  labs(title = "ϕ ≥ 0.55") 


# ggsave(plot = ita_diff_.55,
#        filename = "Plots/Italy diffusion phi=0.55.png", 
#        width = 2400, 
#        height = 2400, 
#        dpi = 300, units = "px")

#graph diffusion with proximity>=0.6
# (colors by iteration step)
ita_diff_.60 <- ggraph(final_graph, layout = layout2) + 
  geom_edge_link(color = "grey") +
  geom_node_point(
    stroke = 0.5,
    aes(
      color = ifelse(
        V(final_graph)$prox_ita_.60_1 == 1, "1",  # Green for prox_ita_.60_1 == 1
        ifelse(
          V(final_graph)$prox_ita_.60_2 == 1, "2",  # Yellow for prox_ita_.60_2 == 1
          ifelse(
            V(final_graph)$prox_ita_.60_3 == 1, "3",  # Orange for prox_ita_.60_3 == 1
            ifelse(
              V(final_graph)$prox_ita_.60_4 == 1, "4",  # Orangered for prox_ita_.60_4 == 1
              ifelse(
                V(final_graph)$ita_rca == 1, "0",  # Black for ita_rca == 1
                "gray47"  # Gray for all other nodes
              )
            )
          )
        )
      ),
      size = V(final_graph)$trade_size / max(V(final_graph)$trade_size),
      alpha = ifelse(
        V(final_graph)$prox_ita_.60_1 == 1 | 
          V(final_graph)$prox_ita_.60_2 == 1 |
          V(final_graph)$prox_ita_.60_3 == 1 |
          V(final_graph)$prox_ita_.60_4 == 1, 1, 
        ifelse(
          V(final_graph)$ita_rca == 1, 1, 0.8 
        )
      )
    )
  ) +
  scale_color_manual(
    values = c("0" = "gray22", "1" = "green2",
               "2" = "gold2", "3" = "darkorange3", 
               "4" = "firebrick", "gray47" = "gray47"),
    name = "Node Classification"
  ) +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 20, hjust = .5)
  ) +
  scale_size_continuous(
    name = "Trade Volume (thousand USD)",
    breaks = seq(volume_quantiles[2], max(V(final_graph)$trade_size), length.out = 10),
    labels = decile_labels[-1],
    range = c(1, 10)
  ) +
  guides(alpha = "none") +
  labs(title = "ϕ ≥ 0.6") 

# ggsave(plot = ita_diff_.60,
#        filename = "Plots/Italy diffusion phi=0.60.png", 
#        width = 2400, 
#        height = 2400, 
#        dpi = 300, units = "px")


#graph diffusion with proximity>=0.65
# (colors by iteration step)
ita_diff_.65 <- ggraph(final_graph, layout = layout2) + 
  geom_edge_link(color = "grey") +
  geom_node_point(
    stroke = 0.5,
    aes(
      color = ifelse(
        V(final_graph)$prox_ita_.65_1 == 1, "1",  # Green for prox_ita_.65_1 == 1
        ifelse(
          V(final_graph)$prox_ita_.65_2 == 1, "2",  # Yellow for prox_ita_.65_2 == 1
          ifelse(
            V(final_graph)$prox_ita_.65_3 == 1, "3",  # Orange for prox_ita_.65_3 == 1
            ifelse(
              V(final_graph)$prox_ita_.65_4 == 1, "4",  # Orangered for prox_ita_.65_4 == 1
              ifelse(
                V(final_graph)$ita_rca == 1, "0",  # Black for ita_rca == 1
                "gray47"  # Gray for all other nodes
              )
            )
          )
        )
      ),
      size = V(final_graph)$trade_size / max(V(final_graph)$trade_size),
      alpha = ifelse(
        V(final_graph)$prox_ita_.65_1 == 1 | 
          V(final_graph)$prox_ita_.65_2 == 1 |
          V(final_graph)$prox_ita_.65_3 == 1 |
          V(final_graph)$prox_ita_.65_4 == 1, 1, 
        ifelse(
          V(final_graph)$ita_rca == 1, 1, 0.8 
        )
      )
    )
  ) +
  scale_color_manual(
    values = c("0" = "gray22", "1" = "green2",
               "2" = "gold2", "3" = "darkorange3", 
               "4" = "firebrick", "gray47" = "gray47"),
    name = "Node Classification"
  ) +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 20, hjust = .5)
  ) +
  scale_size_continuous(
    name = "Trade Volume (thousand USD)",
    breaks = seq(volume_quantiles[2], max(V(final_graph)$trade_size), length.out = 10),
    labels = decile_labels[-1],
    range = c(1, 10)
  ) +
  guides(alpha = "none") +
  labs(title = "ϕ ≥ 0.65") 


ggsave(plot = ita_diff_.65,
       filename = "Plots/Italy diffusion phi=0.65.png",
       width = 2400,
       height = 2400,
       dpi = 300, units = "px")

library(patchwork)

combined_plot <- ita_diff_.55 + ita_diff_.60 + ita_diff_.65 + 
  plot_layout(ncol = 3)
ggsave("Plots/Italy_diffusion_phi_plots.png", 
       combined_plot, width = 7200, height = 2400, 
       dpi = 300, units = "px")

# at proximity>=.55, even after 4 diffusion steps, Italy does not occupy the whole 
# product space

# diffusion occurs more in the core than in the periphery. 
# Average density/centrality (path) of 
# new products for prox...
# Average centrality after diffusion to product with a given proximity:

# Analysis specialization opportunities of Italy####

# ita_.55_1 products
ita_.55_1 <- paths_descr_df %>%
  filter(hs92 %in% V(g)$name[V(g)$prox_ita_.55_1==1]) #71 products
# ita_.55_1 by class
class_ita_55_1 <- ita_.55_1 %>%
  group_by(Classification) %>%
  summarise(perc_class = 100*(n()/length(ita_.55_1$hs92))) %>%
  arrange(perc_class)
# Mineral Products                      2.82
# 2 Plastics / Rubbers                  2.82
# 3 Transportation                      2.82
# 4 Machinery / Electrical              4.23
# 5 Stone / Glass                       4.23
# 6 Animal & Animal Products            5.63
# 7 Miscellaneous                       5.63
# 8 Foodstuffs                          8.45
# 9 Metals                              8.45
# 10 Vegetable Products                  8.45
# 11 Wood & Wood Products                9.86
# 12 Textiles                           15.5 
# 13 Chemicals & Allied Industries      21.1 

#specialization in chemicals (21%) and textiles (16%).

#which are the products within these 71 that have a proximity >=0.6 and 0.65
ita_.55_1 <- ita_.55_1 %>%
  mutate(
  if_prox_presence =
    case_when(hs92 %in% V(g)$name[V(g)$prox_ita_.65_1==1] ~"ϕ ≥ 0.65",
      hs92 %in% V(g)$name[V(g)$prox_ita_.60_1==1] ~"ϕ ≥ 0.60",
      TRUE ~ "ϕ ≥ 0.55" 
              )
)

# select only produt within a proximity ϕ ≥ 0.65 (the ones italy is more likely to
# develop and RCA)

p_prox_.65_1 <- ita_.55_1 %>%
  filter(if_prox_presence=="ϕ ≥ 0.65")
#better description of these products
library(stringr)
p_code <- read.csv(file = here("Data/BACI/product_codes_HS92_V202401b.csv"))
p_prox_.65_1_descr <- p_code %>% 
  filter(str_starts(code, paste0("^", p_prox_.65_1$hs92, collapse = "|")))
# find a description manually when the one provided is not explicative
# 2907 monophenol/polyphenol
# 4418 Woods: windows, parquet panels, wood for contructional work
# 1904 Food preparations: obtained from cereal (by roasting/swelling)
# 6104 Suits, jackets, ensembles, trousers: women's or girls
# 6107 Underwear and nightwear: men's or boys' (knitted or crotched)
# 6111 Garments and clothing accessories: babies'( knitted or crotched)
# 6207 Underwear and nightwear: men's or boys'(not knitted or crotched)
# 6209 Garments and clothing accessories: babies'(not knitted or crotched)
# 7204 Ferrous waste, scrap and ferrous products
# 0702 Vegetables: tomatoes, fresh or chilled
# new descriptions
p_prox_.65_1_nice <- p_prox_.65_1 %>%
  mutate(Description = case_when(hs92=="2907" ~"monophenol/polyphenol",
                                 hs92=="4418" ~"Woods: windows, parquet panels,\nwood for constructional work",
                                 hs92=="1904" ~"Food preparations: obtained from\ncereal (by roasting/swelling)",
                                 hs92=="6104" ~"Suits, jackets, ensembles, trousers:\nwomen's or girls",
                                 hs92=="6107" ~"Underwear and nightwear: men's or boys'\n(knitted or crotched)",
                                 hs92=="6111" ~"Garments and clothing accessories:\nbabies'( knitted or crotched)",
                                 hs92=="6207" ~"Underwear and nightwear:\nmen's or boys'(not knitted or crotched)",
                                 hs92=="6209" ~"Garments and clothing accessories:\nbabies'(not knitted or crotched)",
                                 hs92=="7204" ~"Ferrous waste, scrap and ferrous products",
                                 hs92=="0710" ~"Vegetables: potatoes, leguminous, mixture of veg",
                                 hs92=="0702" ~"Vegetables: tomatoes, fresh or chilled",
                                 TRUE ~Description)) %>%
  select(hs92, Description, Classification)


library(gt)
library(webshot2)

#  table of products within a proximity ϕ ≥ 0.65 at 1 step of iteration
table_gt <- p_prox_.65_1_nice %>%
  gt() %>%
  tab_options(
    table.font.size = 12,  # Adjust font size
    table.width = px(1000)  # Adjust table width
  ) %>%
  tab_header(
    title = "Potential specializations of Italy",
    subtitle = "Products reached by one step of diffusion at ϕ ≥ 0.65"
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(columns = everything())
  )
# Save the table as a PNG
table_gt %>%
  gtsave("Plots/Spec ita.png")


# ita_.55_2 products
ita_.55_2 <- paths_descr_df %>%
  filter(hs92 %in% V(g)$name[V(g)$prox_ita_.55_2==1])
class_ita_55_2 <- ita_.55_2 %>%
  group_by(Classification) %>%
  summarise(perc_class = 100*(n()/length(ita_.55_2$hs92))) %>%
  arrange(perc_class)
# 1 Animal & Animal Products            3.70
# 2 Foodstuffs                          3.70
# 3 Machinery / Electrical              3.70
# 4 Miscellaneous                       3.70
# 5 Plastics / Rubbers                  3.70
# 6 Metals                              7.41
# 7 Textiles                            7.41
# 8 Wood & Wood Products               11.1 
# 9 Vegetable Products                 22.2 
# 10 Chemicals & Allied Industries      33.3 

# ita_.55_3 products
ita_.55_3 <- paths_descr_df %>%
  filter(hs92 %in% V(g)$name[V(g)$prox_ita_.55_3==1])
class_ita_55_3 <- ita_.55_3 %>%
  group_by(Classification) %>%
  summarise(perc_class = 100*(n()/length(ita_.55_3$hs92))) %>%
  arrange(perc_class)
# 1 Vegetable Products                  33.3
# 2 Chemicals & Allied Industries       66.7


# diffusion after 3 steps at proximity >=0.55
ita_55_123 <- paths_descr_df %>%
  filter(hs92 %in% c(V(g)$name[V(g)$prox_ita_.55_1==1],
                     V(g)$name[V(g)$prox_ita_.55_2==1],
                     V(g)$name[V(g)$prox_ita_.55_3==1]))
class_ita_55_123 <- ita_55_123 %>%
  group_by(Classification) %>%
  summarise(perc_class = 100*(n()/length(ita_55_123$hs92))) %>%
  arrange(perc_class)
#   Classification                      perc_class
# 1 Mineral Products                    1.98
# 2 Transportation                      1.98
# 3 Plastics / Rubbers                  2.97
# 4 Stone / Glass                       2.97
# 5 Machinery / Electrical              3.96
# 6 Animal & Animal Products            4.95
# 7 Miscellaneous                       4.95
# 8 Foodstuffs                          6.93
# 9 Metals                              7.92
# 10 Wood & Wood Products               9.90
# 11 Textiles                           12.9 
# 12 Vegetable Products                 12.9 
# 13 Chemicals & Allied Industries      25.7 


#dataframe on specialization opportunities at every step
diffusion_df <- data.frame(
  name = V(g)$name,
  ita_rca = V(g)$ita_rca,
  prox_ita_.55_1 = V(g)$prox_ita_.55_1,
  prox_ita_.60_1 = V(g)$prox_ita_.60_1,
  prox_ita_.65_1 = V(g)$prox_ita_.65_1,
  prox_ita_.55_2 = V(g)$prox_ita_.55_2,
  prox_ita_.60_2 = V(g)$prox_ita_.60_2,
  prox_ita_.65_2 = V(g)$prox_ita_.65_2,
  prox_ita_.55_3 = V(g)$prox_ita_.55_3,
  prox_ita_.60_3 = V(g)$prox_ita_.60_3,
  prox_ita_.65_3 = V(g)$prox_ita_.65_3,
  centrality = V(g)$centrality,
  norm_centrality = V(g)$norm_centrality,
  class = V(g)$class,
  descr = V(g)$description
) %>%
  mutate(steps= case_when((prox_ita_.55_3==1 |
                            prox_ita_.60_3==1 |
                            prox_ita_.65_3==1) ~ 3,
                          (prox_ita_.55_2==1 |
                             prox_ita_.60_2==1 |
                           prox_ita_.65_2==1) ~ 2,
                          (prox_ita_.55_1==1 |
                             prox_ita_.60_1==1 |
                             prox_ita_.65_1==1) ~ 1,
                          ita_rca==1 ~ 0)) %>%
  mutate(prox = case_when(
    (prox_ita_.65_1 == 1 | prox_ita_.65_2 == 1 | prox_ita_.65_3 == 1) ~ "ϕ ≥ 0.65",
    (prox_ita_.60_1 == 1 | prox_ita_.60_2 == 1 | prox_ita_.60_3 == 1) ~ "ϕ ≥ 0.60",
    (prox_ita_.55_1 == 1 | prox_ita_.55_2 == 1 | prox_ita_.55_3 == 1) ~ "ϕ ≥ 0.55",
    TRUE ~ "ϕ ≥ 0.55, ϕ ≥ 0.60, ϕ ≥ 0.65" 
  )) %>% filter(!is.na(steps)) %>%
  separate_rows(prox, sep = ", ") 

# total number of products Italy can diffuse to
# after 3 steps of diffusion at fifferent levels of proximities
np_diffusion_123 <- diffusion_df %>%
  filter(steps!=0)%>%
  group_by(prox) %>%
  summarise(n= n()) %>%
  mutate(perc_change = (n - lag(n)) / lag(n) * 100)

#products reached at the third step
p_diffusion_3<-diffusion_df %>%
  filter(steps==3)%>%
  group_by(prox, steps) %>%
  summarise(n= n())


# From the viz, it seems that diffusion occurs more in the core than in the periphery. 
# Average centrality of new products for prox... The new products have an average centrality 
#lower than the one of the product in which Italy already has an RCA: diffusion to more peripherical products.
#BUT overall the Average centrality of Italy after  3 steps of diffusion to product within any proximity
# 
#average centrality of Italy after 3 steps specialization at given proximity
ita_avg_ctr_after_3_diff <- 
diffusion_df %>%
  group_by(prox) %>%
  summarise("Average Centrality"=
    mean(centrality)) %>%
  rename("Proximity Considered"=prox)

ggtexttable(ita_avg_ctr_after_3_diff, theme = ttheme("light"), rows = NULL) %>%
  tab_add_footnote(text = "*After 3 steps of diffusion", size = 8)
ggsave("Plots/After 3 diff avg centrality Italy.png", width = 4, height = 1.5, dpi = 300)



ggplot(diffusion_df, aes(x = steps, y = centrality, color = prox)) +
  stat_summary(fun = mean, geom = "point", size = 4, shape = 16) +
  stat_summary(fun = mean, geom = "line", size = 1) + 
  labs(x = "Steps", y = "Average Centrality", color = "") + 
  scale_color_manual(
    values = c("ϕ ≥ 0.55" = "green2", 
               "ϕ ≥ 0.60" = "yellow3", 
               "ϕ ≥ 0.65" = "darkorange3")
  ) +  
  theme_bw() + 
  theme(legend.position = "bottom") 
ggsave(filename = "Plots/Diff by prox.png", 
       height = 1500,
       width = 1700, units = "px") 
#plot shows the aveagre centrality of the new specializations
# at different proximity threshold at x steps of iteration

# increase in centrality only after the first step with phi >=0.6,
# specialization leads to worst network positioning