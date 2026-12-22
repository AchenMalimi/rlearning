library ( DBI )
library (RSQLite)
library(xts)
library(factoextra)


#read the CSV file
candles <- read.csv("C:/Users/User/Desktop/crypto-candles.csv")

candles$TIMESTAMP <- as.POSIXct(candles$TIMESTAMP)

#show the first 6 rows and columns
head (candles)

#load and show all trading pairs
all_pairs <- unique(candles[, "SYMBOL"])
all_pairs

prices=NULL

#a for loop to pair and select same symbol rows, close and convert values to xts format
#and add the output to prices table
for(pair in all_pairs) {
  temp <- candles[candles$SYMBOL == pair, ] #selecting the rows of the pair
  
  temp <- as.xts(temp[, "CLOSE"], order.by = temp[, "TIMESTAMP"]) #close as xts
  
  prices <- cbind(prices, temp) #add to prices table
}

colnames(prices) <- all_pairs #to name the column symbols
#output 10 rows of data and 5 symbols
head (prices [ , sample (1:ncol (prices), 5)] , 10)



#fill the 'notavailable' values in reverse order
prices <- na.locf(prices, fromLast = TRUE)

#change prices to log returns
log_returns = diff.xts (prices, lag = 1, log = TRUE, na.pad = FALSE )





#printing the dimensions of the computed table and the first 10 rows, 5 columns  
dim(log_returns) 
head (log_returns [ , sample (1:ncol (log_returns) , 5) ] , 10)


#computing the distance matrix of the log-returns data
logdist = dist(log_returns, method = 'euclidean')
hc= hclust(logdist, method="ward.D") 
plot(hc)


logkm= kmeans(scale(log_returns), centers=10)

fviz_cluster(logkm, data = scale (log_returns), repel = TRUE)

fviz_nbclust(scale(logkm), kmeans, k.max = 20, method = "silhouette")

fviz_cluster(logkm, data = scale(logkm), axes = c(3,4) , repel = TRUE )
