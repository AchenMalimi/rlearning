library(DBI)
library(RSQLite)
library(xts)
library(factoextra)
library(kohonen)
library(corrplot)

# Fill missing values
prices = na.locf(prices, fromLast = TRUE)

# Calculate log returns
log_returns = diff.xts(
  prices,
  lag = 1,
  log = TRUE,
  na.pad = FALSE
)

# removing the remaining missing values
log_returns = na.omit(log_returns)

# transpose the table so that Rows = pairs, Columns = timestamps
crypto_data = t(log_returns)

# scaling the transposed data
crypto_scaled = scale(crypto_data)

head(crypto_scaled)

# Correlation matrix
corr_matrix <- cor(t(crypto_scaled), method = "pearson")

# Visualizing the correlation matrix
corrplot(corr_matrix,  method = "color",  type = "upper",  tl.cex = 0.7,
         title = "Correlation Matrix of Trading Pairs")


# PCA prep
crypto_pca = prcomp(t(crypto_scaled), center = TRUE, scale. = TRUE)

# PCA summary
summary(crypto_pca)

# Variance explained
crypto_pca$importance
crypto_pca$scale

# Scree plot
plot(
  crypto_pca,
  type = "lines",
  main = "Scree Plot"
)

# PCA visualization
library(factoextra)

fviz_pca_ind(
  crypto_pca
)

fviz_eig(crypto_pca, col.var = "black", addlabels = TRUE)

fviz_pca_var(crypto_pca, col.var = "contrib", gradient.cols = c("blue","yellow","red"), 
             repel = TRUE, title="PCA Correlation Circle");

#distance matrix
logdist <- dist(crypto_scaled, method = "euclidean")
dist_matrix <- as.matrix(logdist) # as a matrix

head(dist_matrix)

# distance matrix heat map
heatmap(dist_matrix, main = "Distance Matrix of Trading Pairs")






#KMEANS

set.seed(123) #starting point for the random generator, get same no. of cluster assignments each time)

#clusters the scaled transposed data into 2 clusters; Bullish (+returns) and Bearish (-ve returns)
logkm = kmeans(crypto_scaled,  centers = 2, nstart = 25) 

# Cluster visualization
fviz_cluster(logkm,  data = crypto_scaled,  repel = TRUE, palette=c("green","red"), 
             main = "K-Means Cluster Plot")


clusternames = factor(logkm$cluster, levels = c(1,2), labels = c("Bullish","Bearish"))


#kmean centroids
logkm$centers
head.matrix(logkm$centers)


# PCA prep
crypto_pca <- prcomp(crypto_scaled, center = TRUE,scale. = TRUE)

# PCA summary
summary(crypto_pca)

# PCA plot - plotting
plot(crypto_pca, type = "lines",  main = "Scree Plot")


fviz_pca_ind(crypto_pca,  col.ind = logkm$cluster,  palette = c("green","red"),
  addEllipses = TRUE, habillage = clusternames,
  legend.title = "Clusters"
)

fviz_pca_biplot(crypto_pca)
fviz_pca_var(crypto_pca, col.ind = logkm$cluster)

# ----------------------------
# Hierarchical Clustering
# ----------------------------

#distancematrix
logdist = dist(crypto_scaled,  method = "euclidean")

# Hierarchical Clustering
hc = hclust(logdist, method = "ward.D2")

plot(hc,main = "Hierarchical Cluster Plot of the Trading Pairs",  xlab = "Trading Pairs",
  sub = "", cex = 0.7)

# Draw clusters
rect.hclust(hc,  k = 2,  border = 2:11)



#Self- organising maps for the Trading pairs
som_grid= somgrid(xdim=15, ydim=15, topo ="hexagonal", neighbourhood.fct ="gaussian")

#training the model for 2000 cycles
modeltrain = som(crypto_scaled, grid=som_grid, rlen=2000)

#plotting the trained SOM
plot(modeltrain, shape = "straight", type = "mapping"
     , labels = rownames(crypto_data), cex=.5, pallete.name= terrain.colors(6))

