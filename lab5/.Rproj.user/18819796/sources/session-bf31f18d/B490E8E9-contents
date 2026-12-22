install.packages("DBI")
install.packages("RSQLite")
install.packages("xts")


library(DBI)
library(RSQLite)
library(xts)
library(zoo)
library(corrplot)
library(factoextra)
library(kohonen)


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




#change prices to log returns
log_returns = diff.xts (prices, lag = 1, log = TRUE, na.pad = FALSE )

#fill the 'notavailable' values in reverse order
prices <- na.locf(prices, fromLast = TRUE)



#printing the dimensions of the computed table and the first 10 rows, 5 columns  
dim(log_returns) 
head (log_returns [ , sample (1:ncol (log_returns) , 5) ] , 10)
#the selected graph to be plotted
symbols <- c("BTCUSD", "ZRXUSD", "APTUST")


#prices plots
for(pair in symbols) {
  plot(prices[, pair], main = paste("Price:", pair), col = "blue", lwd = 2)
  
#log return plots
  plot(log_returns[, pair], main = paste("Log Returns:", pair), col = "red", lwd = 2)
}


#pair distributions

#selected pairs
pairs <- c("BTCUSD", "ZRXUSD", "APTUST")
par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))

#for-loop, to iterate the distribution histograms for the selected pairs
for(pair in pairs) {
  
  # Price histogram
  hist(as.numeric(prices[, pair]), main = paste(pair, "- Price Distribution"),
       xlab = "Price",
       ylab = "Frequency",
       breaks = 30,
       col = "lightblue")
  
  # Log return histogram
  hist(as.numeric(log_returns[, pair]), main = paste(pair, "- Log Return Distribution"),
       xlab = "Log Return",
       ylab = "Frequency",
       breaks = 30,
       col = "lightgreen")
}

