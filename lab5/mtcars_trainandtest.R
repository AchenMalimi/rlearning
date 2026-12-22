plot(mtcars[, c("disp","hp")], col = "blue")
abline(a=20, b=1, col="red")

fitted.hp = 40 + .5 * mtcars$disp

points(mtcars$disp, fitted.hp, col="red")

errors = mtcars$hp - fitted.hp

sqrt(mean(errors ^2))

cor(mtcars$hp, fitted.hp)

z = lm(hp~disp, data = mtcars)

z$coefficients

abline (z$coefficients, col = "magenta")

sqrt(mean(z$residuals^2))
cor(mtcars$hp, z$fitted.values)

#ex2
train.rows = 1:round(nrow(mtcars)*.8)

set.seed(42)
train.rows = sample (1:nrow(mtcars), round(nrow(mtcars)*.8))

train.set = mtcars[train.rows,]
test.set = mtcars[-train.rows,]

dim(train.set)
dim(test.set)


plot(train.set[, c("disp","hp")], col = "blue")
points(test.set[,c("disp","hp")], col = "darkgreen")

z = lm(hp~disp, data = train.set)
abline(z$coefficients, col ="red")

predicted.hp = z$coefficients[1] + z$coefficients[2] * test.set$disp

errors = test.set$hp - predicted.hp


sqrt(mean(errors^2))
cor(test.set$hp, predicted.hp)

sqrt(mean(z$residuals^2))
cor(train.set$hp, z$fitted.values)
