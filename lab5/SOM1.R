library(kohonen)
data(mtcars)

#5x5 SOM
som_grid = somgrid(xdim=5, ydim = 5)

#train SOM model for 1000 cycles
som_model = som(scale(mtcars), grid=som_grid, rlen=1000)

#plot SOM
plot(som_model)

#plot SOM as rectangles or piecharts(straight/round)
plot(som_model, shape="straight")

# If you want to show where on the grid are different cases from the dataset (i.e. cars in this
#case), then you should use plot of type = "mapping":
plot(som_model, type = "mapping", labels = rownames(mtcars), cex =.5)

plot(som_model, type="changes")

som_grid = somgrid(xdim = 5, ydim = 5, topo = "hexagonal", neighbourhood.fct = "gaussian")

som_model= som(scale(mtcars), grid=som_grid, rlen=1000, alpha=c(.05,.01))



#QUESTION2
#plotting singular properties
plot(som_model, type = "property", property = getCodes(som_model)[,"mpg"], main="mpg", shape="straight")

#plotting qsec with colors
plot(som_model, type = "property", property = getCodes(som_model) [,"wt"], main="wt", palette.name = terrain.colors)



