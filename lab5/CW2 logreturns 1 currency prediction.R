#Checks for BTCEUR init 6 rows
head(log_returns$BTCEUR)

#day t+1 lag f(x)
nlags <- function (x , n ) {
 result <- NULL
  for ( k in 1: n ) {
result <- cbind ( lag (x , k ) , result ) }
return ( result )
 }

#view BTCEUR and next 2 columns created by the f(x)
head(nlags(log_returns$BTCEUR, n=3))


prepare.data <- function (y , x , n ) {
  result <- cbind ( nlags (x , n ) , y )
  result <- result [ -(1: n ) ,]
  colnames ( result ) [ ncol ( result ) ] <- "y"
  return ( result )
}

head(prepare.data(y=log_returns$BTCEUR, x=log_returns$BTCEUR, n=3))



#storing the output in a temporary variable-tempo
tempo = prepare.data(y = log_returns$BTCEUR, x=log_returns$BTCEUR, 3)

#training and testing split
train.rows=  1:round(nrow(tempo)*.8)
train.set = tempo[train.rows,]
test.set = tempo[-train.rows,]


#linear regression model training
z=lm(y~., data = train.set)

pred.values = predict.lm(z, newdata = test.set)

#error calcluations
errors = test.set$y - pred.values
sqrt(mean(errors^2))
cor(pred.values, test.set$y)

plot (pred.values , test.set$y, main = "Predicted Value validation Plot",
      xlab = "Predicted values", ylab = "Actual values (Y- testing values)")
abline (lm( y~., data = cbind(pred.values, test.set$y)) , col = "red")


mrr = function(predicted, observed) {
  log.rate = sign(predicted) * sign(observed)*abs(observed)
  return (exp(mean(log.rate))-1)
}

#mean rate return evaluation
mrr(pred.values, test.set$y)

