#cluster grid different colors
library(factoextra)

som.km = kmeans ( getCodes (som_model), centers = 5)$ cluster
                
plot(som_model, type = "mapping", bgcol = rainbow(5)[som.km], labels = rownames(mtcars),
     cex = .5, shape = "straight")

som.hc = cutree(hclust(dist(getCodes(som_model), method = "manhattan"), method = "ward.D"), k=5)

plot(som_model, type="mapping", bgcol= rainbow(5)[som.hc], labels = rownames(mtcars), cex=.5, shape="straight")                

add.cluster.boundaries(som_model, som.hc)                



#QUESTION4
#create SOM and train
som_grid <- somgrid ( xdim = 10 , ydim = 10 , topo = "hexagonal")
som_model <- som (log.returns, grid = som_grid, rlen =2000 , alpha = c(.05 ,.01) , keep.data = TRUE )
