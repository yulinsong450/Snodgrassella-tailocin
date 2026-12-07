# ---
# title: "Song et al., Tailocin as an alternative weapon to type VI secretion system in bee gut symbionts"
# author: "Yulin Song"
# email: "yulinsong450@gmail.com"
# date: "2026-12"
# note: "adapted from https://doi.org/10.5281/zenodo.10729591"
# ---

# load libraries
library(factoextra) # version 2.0.0
# set the seed
set.seed(123)

# load and tidy phage data from mash 
tbl <- read.table("Snod_prophage_tailocin_mash_results.txt",header=FALSE,row.names=1)
colnames(tbl) <- rownames(tbl)

# find optimal amount of viral element clusters in our mash data
# Elbow method
fviz_nbclust(tbl, kmeans, method = "wss",k.max = 10) +
 geom_vline(xintercept = 5, linetype = 2) +
  labs(subtitle = "Elbow method") # k = 5

# plot k-means using 5 clusters 
tbl2 <- as.matrix(tbl)
c5 <- kmeans(tbl2, 5,nstart=20)
# write.csv(c5$cluster, "clusters_5.csv")
# table(c5$cluster)

p5 <- fviz_cluster(c5, data = tbl2, ellipse = FALSE, show.clust.cent = FALSE,
                   palette = c("#58137b","#1c78ac","#78b82d","#aa8800","#c04000"),
                   geom = "none", ggtheme = theme_bw(), main = "") + 
      # Overlays points with a black border (stroke) and fills them by cluster
      geom_point(aes(fill = cluster), color = "grey20", shape = 21, size = 3) +
      theme(legend.position = "none", 
            axis.text = element_text(size = 12),
            axis.title = element_text(size = 14))
print(p5)
