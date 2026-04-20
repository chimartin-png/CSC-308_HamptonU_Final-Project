# Read dataset
data <- read.csv("Airline_Delay_Cause.csv")

# Preview
head(data)
str(data)
summary(data)

# Average arrival delay by airline
airline_delay <- aggregate(arr_delay ~ carrier_name, data = data, mean)

# Sort ascending
airline_delay <- airline_delay[order(airline_delay$arr_delay), ]

# View top 10 airlines with most delay
top10 <- tail(airline_delay, 10)

# Increase left margin
par(mar = c(5, 12, 4, 2))

# Bar plot
barplot(top10$arr_delay,
        names.arg = top10$carrier_name,
        horiz = TRUE,
        main = "Arrival Delay of Top 10 Airlines",
        xlab = "Amount of Delays",
        col = "blue",
        las = 1)

# Convert Month to Season
data$season <- ifelse(data$month %in% c(12,1,2), "Winter",
                ifelse(data$month %in% c(3,4,5), "Spring",
                ifelse(data$month %in% c(6,7,8), "Summer", "Fall")))

# Average delay by season
season_delay <- aggregate(arr_delay ~ season, data = data, mean)

# Bar plot
barplot(season_delay$arr_delay,
        names.arg = season_delay$season,
        main = "Average Delay by Season",
        xlab = "Seasons",
        ylab = "Avg Delay",
        col = "orange")

# Average delay per airport
airport_delay <- aggregate(arr_delay ~ airport, data = data, mean)

# Total flights per airport
airport_density <- aggregate(arr_flights ~ airport, data = data, sum)

# Merge
merged <- merge(airport_delay, airport_density, by = "airport")

# Scatter plot
plot(merged$arr_flights, merged$arr_delay,
     main = "Airport Density vs Delay",
     xlab = "Total Flights (Density)",
     ylab = "Average Delay",
     pch = 19,
     col = "red")

# Trend line
abline(lm(arr_delay ~ arr_flights, data = merged), col = "black", lwd = 2)

# Sum delays
carrier <- sum(data$carrier_delay, na.rm = TRUE)
late <- sum(data$late_aircraft_delay, na.rm = TRUE)
weather <- sum(data$weather_delay, na.rm = TRUE)
nas <- sum(data$nas_delay, na.rm = TRUE)
security <- sum(data$security_delay, na.rm = TRUE)

total <- carrier + late + weather + nas + security

# Controllable %
controllable <- carrier + late
percent_controllable <- (controllable / total) * 100

percent_controllable

delay_types <- c(carrier, late, weather, nas, security)

barplot(delay_types,
        names.arg = c("Carrier","Late Aircraft","Weather","NAS","Security"),
        main = "Delay Causes",
        col = "purple")

# Average delay by month
monthly_delay <- aggregate(arr_delay ~ month, data = data, mean)

# Line plot
plot(monthly_delay$month, monthly_delay$arr_delay,
     type = "l",
     main = "Delays Throughout the Year",
     xlab = "Month",
     ylab = "Average Delay",
     col = "black",
     lwd = 2)
