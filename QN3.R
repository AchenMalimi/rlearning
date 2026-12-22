#reading the dataset
ev_data <- read.csv("C:/Users/User/Desktop/Data analytics data/ev-data.csv")

#graphs
plot(ev_data$Range, ev_data$Battery,
     main = "Range vs Battery Size",
     ylab = "Battery Size (kWh)",
     xlab = "Range (km)",
    )
abline(lm(Battery~Range, data = ev_data), col = "red")



plot(ev_data$To100sec, ev_data$TopSpeed,
     main = "Acceleration vs Top Speed",
     xlab = "0-100 km/h Time (sec)",
     ylab = "Top Speed (km/h)",
  )
abline(lm(To100sec~TopSpeed, data = ev_data), col = "blue")

plot(ev_data$WhperKm, ev_data$FastChargeSpeed,
     main = "Watt-hour/kilometer vs Charging speed",
     ylab = "Watt-hour/kilometer(Wh/Km",
     xlab = "Charging speed (kW)",
)
abline(lm(FastChargeSpeed~WhperKm, data = ev_data), col = "yellow")


max_range_car <- rownames(ev_data)[which.max(ev_data$Range)]
max_range_value <- max(ev_data$Range)

print("Car with Maximum Range:")
print(paste(max_range_car, "-", max_range_value, "km"))






efficientcar <- rownames(ev_data)[which.min(ev_data$WhperKm)]
min_wh <- min(ev_data$WhperKm)
print("most efficient car:")
print(paste(efficientcar, "-", min_wh, "Wh/km"))


fastcar <- rownames(ev_data)[which.max(ev_data$TopSpeed)]
max_speed <- max(ev_data$TopSpeed)
print("Fastest Car:")
print(paste(fastcar, "-", max_speed, "km/h"))


accelcar <- rownames(ev_data)[which.min(ev_data$To100sec)]
min_acceleration <- min(ev_data$To100sec)

cat(accelcar, "-", min_acceleration, "seconds")


cheapest_car <- rownames(ev_data)[which.min(ev_data$Price)]
min_price <- min(ev_data$Price)

cat(cheapest_car,min_price)
