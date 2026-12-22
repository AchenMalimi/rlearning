#load the library
library (lpSolve)

#function
isoline <- function (c, d , z, ... ) {
 a = z/d
 b = -c/d 
return ( function ( x ) a + b*x )
}

f.obj = c(3000,1500)
f.con = matrix(c(1, 2, 3, 1), ncol = 2, byrow = TRUE)
f.dir <- c("<=", "<=")
f.rhs = c(2000, 3000)

#solving
f.sol <- lp ("max", f.obj, f.con, f.dir, f.rhs)

#verification Verify whether the solution and the optimal value of the objective function correspond to those
#found in the lecture by examining the variables:

f.sol$solution
f.sol$objval
f.sol



#graph plotting
# Create x values
x <- seq(0, 2200, by = 1)

# Constraint equations
# x + 2y = 2000
y1 <- (2000 - x) / 2 

# 3x + y = 3000
y2 <- 3000 - 3*x            

# the first constraint
plot(x, y1,
     type = "l",
     col = "blue",
     lwd = 2,
     ylim = c(0, 1200),
     xlim = c(0, 2200),
     xlab = "Number of ICE Cars (x)",
     ylab = "Number of EVs (y)",
     main = "CW1 Qn2: Linear Programming  Feasible Region")

# second constraint
lines(x, y2, col = "red",lwd = 2)

#the axes
abline(h = 0, v = 100)

# Feasible region and shading 
feasible.x <- c(0, 0, 800, 1000)
feasible.y <- c(0, 1000, 600, 0)

polygon(feasible.x, feasible.y, col = rgb(0, 1, 0, 0.3), border = NA)

# The optimal point
points(800, 600, pch = 19, col = "black", cex = 1.5)

# optimal point label
text(800, 600, labels = "(800, 600)", pos = 4)

#the other edge points
points(c(0,0,1000), c(0,1000,0), pch = 19)

text(0,1000, labels = "(0,1000)", pos = 4)
text(1000,0, labels = "(1000,0)", pos = 4)

#equation labels
text(1500, 300, labels = "x + 2y = 2000", col = "blue", pos = 4)
text(700, 850, labels = "3x + y = 3000", col = "red", pos = 4)

# showing the isoprofit line
yiso <- 2200 - 2*x
lines(x, yiso, col = "purple", lwd = 2, lty = 2)
text(500, 1200, labels = "3000x + 1500y = 3,300,000", col = "purple", pos = 3)

