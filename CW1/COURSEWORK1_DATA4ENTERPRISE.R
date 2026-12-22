# Creating the function
cashflow <- function(df, rate){
  
#net returns calculations
  df$Returns = df$inflow - df$outflow
  df$n = 1:nrow(df)
  
# calculating the present value factor using the formula 
  df$pvf = 1 / ((1 + rate)^df$n)
# returns
  df$pvreturn <- df$Returns * df$pvf
  
# net present value (NPV) Calculations
  NPV <- sum(df$pvreturn)
  return(NPV)
}

df <- data.frame(
  year = c(2026, 2027, 2028, 2029, 2030, 2031),
  outflow = c(30, 20, 10, 5, 5, 5),
  inflow = c(0, 5, 5, 10, 30, 40)
)

# the varying rates simplified from their % form as required

rate1 <- cashflow(df, 0.01)

rate5 <- cashflow(df, 0.05)

rate10 <- cashflow(df, 0.10)

rate15 <- cashflow(df, 0.15)

# Display results
rate1
rate5
rate10
rate15
# Results table
results <- data.frame(
  Discount_Rate = rates * 100,
  NPV = round(NPV_values, 5)
)

print(results)

# PlotTING the graph NPV against discount rates from 0% to 15% 
plot(plot_rates * 100, plot_NPV,
     type = "l",
     col = "blue",
     lwd = 2,
     xlab = "Discount Rate (%)",
     ylab = "Net Present Value (NPV)",
     main = "NPV against Discount Rate",
     xlim = c(0, 16),
     ylim = c(-12, 14),
     
     # hide default axes
     xaxt = "n",
     yaxt = "n"
)

# even numbers only on the x and y axis
axis(1, at = seq(0, 16, by = 1))
axis(2, at = seq(-12, 14, by = 2))

#the lines
abline(h = 0, col = "red", lty = 2, lwd = 2)
abline(v = 7, col = "green", lty = 2, lwd = 2)
grid()