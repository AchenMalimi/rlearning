install.packages("remotes")
library(remotes)

install_github("bips-hb/neuralnet")

library(neuralnet)

set.seed(42)
train.rows = sample(1:nrow(mtcars), round(nrow(mtcars)*.8))
train.set = mtcars[train.rows,]
test.set = mtcars[-train.rows,]

z.nn = neuralnet(hp~ disp + cyl + carb,        #FORMULA
                 data = scale(train.set),      #train on scaled data
                 rep = 10,
                 hidden = c(2),
                 act.fct = "logistic", 
                 linear.output = TRUE) #use this for regression

plot(z.nn, rep = "best")

z.nn$weights


pred.values = predict(z.nn, newdata = scale(test.set))

errors = scale(test.set$hp) - pred.values
sqrt(mean(errors^2))
cor(pred.values, scale(test.set$hp))

plot(pred.values, scale(test.set$hp), col = "blue", xlab= "predicted", ylab = "measured")
abline(lm(y~., data = data.frame(x=pred.values, y = scale(test.set$hp))), col = "red")

pred.values

unscale = function(scaled.vals, orig.data){
        m= mean(orig.data)
        s= sd(orig.data)
        scaled.vals * s+m
}