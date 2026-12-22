library(lpSolve)

# Objective function
f.obj <- c(3000, 1500, 6000)

# Constraints
f.con <- matrix(c(
  1, 2, 3,
  3, 1, 4,
  1, 0, 0
), ncol = 3, byrow = TRUE)

f.dir <- c("<=", "<=", ">=")
f.rhs <- c(2000, 3000, 100)

# Solve LP
f.sol <- lp("max", f.obj, f.con, f.dir, f.rhs)

f.sol$solution
f.sol$objval

# Extract solution
x_opt <- f.sol$solution[1]
y_opt <- f.sol$solution[2]

# ---- PLOT SETUP ----
x <- seq(0, 1000, by = 10)

# Convert constraints into lines (assuming z = 0 plane projection)
# Constraint 1: x + 2y + 3z <= 2000 → treat z=0 → x + 2y = 2000
y1 <- (2000 - x) / 2

# Constraint 2: 3x + y + 4z <= 3000 → 3x + y = 3000
y2 <- (3000 - 3*x)

# Constraint 3: x >= 100 → vertical line

# ---- BASE PLOT ----
plot(x, y1, type="l", col="blue", ylim=c(0, 1500),
     xlab="X", ylab="Y",
     main="LP Feasible Region & Optimal Solution")

lines(x, y2, col="red")

abline(v = 100, col="green")

# ---- FEASIBLE REGION (approx visual shading) ----
polygon(
  c(100, 100, 500, 200),
  c(0, 800, 0, 0),
  col=rgb(0,1,0,0.2),
  border=NA
)

# ---- OPTIMAL POINT ----
points(x_opt, y_opt, pch=19, col="black", cex=1.5)
text(x_opt, y_opt, labels="Optimal", pos=4)

# ---- ISO-PROFIT LINE ----
z_opt <- f.sol$objval
iso <- function(x) (z_opt - 3000*x)/1500

lines(x, iso(x), lty=2, col="purple")
