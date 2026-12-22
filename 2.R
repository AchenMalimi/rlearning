#load the library
library (lpSolve)
#function
isoline <- function (c, d , z, ... ) {
  a = z/d
  b = -c/d 
  return ( function ( x ) a + b*x )
}

f.obj = c(3000,1500,6000)
f.con = matrix(c(1, 2, 3, 3, 1, 4, 1,0,0), ncol = 3, byrow = TRUE)
f.dir <- c("<=", "<=", ">=")
f.rhs = c(2000, 3000, 100)

#solving
f.sol <- lp ("max", f.obj, f.con, f.dir, f.rhs)

#verification Verify whether the solution and the optimal value of the objective function correspond to those
#found in the lecture by examining the variables:
f.sol$solution
f.sol$objval
f.sol







# x + 2y <= 2000
c1 <- function(x) (2000 - x)/2

# 3x + y <= 3000
c2 <- function(x) 3000 - 3*x

# x + 2y >= 3000
c3 <- function(x) (3000 - x)/2

# Plot setup
plot(0, 0,
     type = "n",
     xlim = c(0, 3500),
     ylim = c(0, 2000),
     xlab = "X (ICE Cars)",
     ylab = "Y (EV Cars)",
     main = "Feasible Region (h = 0)")

# Draw constraint lines
curve(c1(x), from = 0, to = 3000,
      add = TRUE, lwd = 2)

curve(c2(x), from = 0, to = 1000,
      add = TRUE, lwd = 2)

curve(c3(x), from = 0, to = 3000,
      add = TRUE, lwd = 2, lty = 2)

# Labels
text(2500, 300, "x + 2y = 2000", pos = 4)
text(700, 900, "3x + y = 3000", pos = 4)
text(2200, 600, "x + 2y = 3000", pos = 4)

# Axes
abline(h = 0, v = 0)

# Find intersection points
A <- c(0,1500)      # x+2y=3000 with y-axis
B <- c(750,750)     # x+2y=3000 and 3x+y=3000
C <- c(1000,0)      # 3x+y=3000 with x-axis

# Feasible region
polygon(
  x = c(A[1], B[1], C[1]),
  y = c(A[2], B[2], C[2]),
  density = 20
)

# Mark vertices
points(c(A[1],B[1],C[1]),
       c(A[2],B[2],C[2]),
       pch = 19)

text(A[1],A[2], "(0,1500)", pos=4)
text(B[1],B[2], "(750,750)", pos=4)
text(C[1],C[2], "(1000,0)", pos=4)