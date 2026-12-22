library(pls)
#Checks for BTCEUR init 6 rows
head(log_returns$BTCEUR)

#day t+1 lag f(x)
nlags <- function (x , n ) {
  result <- NULL
  for ( k in 1: n ) {
    result <- cbind ( lag (x , k ) , result ) }
  return ( result )
}

#viewing BTCEUR, BTCGBP,BTCJPY consecutive columns created by the f(x)
head(nlags(log_returns[ ,c("BTCEUR","BTCGBP", "BTCJPY")], n=3))


prepare.data <- function (y , x , n ) {
  result <- cbind ( nlags (x , n ) , y )
  result <- result [ -(1: n ) ,]
  colnames ( result ) [ ncol ( result ) ] <- "y"
  return ( result )
}



head(prepare.data(y=log_returns$BTCEUR, 
                  x=log_returns[ ,c("BTCEUR","BTCGBP", "BTCJPY")] , n =3))


#storing the output in a temporary variable-tempo
tempo = prepare.data(y = log_returns$BTCEUR, x=log_returns[ ,c("BTCEUR","BTCGBP", "BTCJPY")], n =3)
tempo = as.data.frame(tempo)


#training and testing split
train.rows=  1:round(nrow(tempo)*.8)
train.set = tempo[train.rows,]
test.set = tempo[-train.rows,]


#linear regression model training
z.lm =lm(y~., data = train.set)

pred.lm = predict.lm(z.lm, newdata = test.set)

#PCR training
z.pcr = pcr(y~., data= train.set, validation="CV", scale=TRUE)

#validation plot
validationplot(z.pcr, val.type = "MSEP")
validationplot(z.pcr, val.type = "RMSEP")
validationplot(z.pcr, val.type = "R2")

pred.pcr= predict(z.pcr, ncomp=4, newdata = test.set) #pcr prediction
pred.pcr = as.vector(pred.pcr) #prc prediction output as a vector
summary(z.pcr)

#PLS training
z.pls = plsr(y~., data= train.set, validation="CV", scale= TRUE)

#Validation plot pls
validationplot(z.pls, val.type = "MSEP")
validationplot(z.pls, val.type = "RMSEP")
validationplot(z.pls, val.type = "R2")

pred.values.pls = predict(z.pls, ncomp=4, newdata = test.set) #pls prediction
pred.values.pls = as.vector(pred.values.pls) #pls prediction output as vector

# Root Mean Square Error
rmse <- function(actual, predicted){
  sqrt(mean((actual - predicted)^2))}

# Correlation
corr <- function(actual, predicted){
  cor(actual, predicted)}


# Mean Absolute Error
mae <- function(actual, predicted){
  mean(abs(actual - predicted))
}

# Coefficient of Determination R2
r2 <- function(actual, predicted){
  1 - sum((actual - predicted)^2) /
    sum((actual - mean(actual))^2)
}

# model eval
results = data.frame(Model = c("Linear Regression","PCR","PLS"),
                     
                    RMSE = c(rmse(test.set$y, pred.lm),rmse(test.set$y, pred.pcr),
                             rmse(test.set$y, pred.values.pls)),
                    
                    MAE = c(mae(test.set$y, pred.lm),mae(test.set$y, pred.pcr),
                            mae(test.set$y, pred.values.pls)),
                    
                    Correlation = c(corr(test.set$y, pred.lm),corr(test.set$y, pred.pcr),
                                    corr(test.set$y, pred.values.pls)),
                    
                    R2 = c(r2(test.set$y, pred.lm),r2(test.set$y, pred.pcr),
                           r2(test.set$y, pred.values.pls)))

print(results)

# Linear Regression
plot(pred.lm, test.set$y, main = "Linear Regression", xlab = "Predicted",
     ylab = "Observed")
abline(0,1,col="red")

# PCR
plot(pred.pcr, test.set$y, main = "Principal Component Regression", xlab = "Predicted",
  ylab = "Observed")
abline(0,1,col="blue")

# PLS
plot(pred.values.pls, test.set$y,main = "Partial Least Squares", xlab = "Predicted",
     ylab = "Observed")
abline(0,1,col="darkgreen")
