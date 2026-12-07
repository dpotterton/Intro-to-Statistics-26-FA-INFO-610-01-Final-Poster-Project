packages <- c("tidycensus", "tidyplots", "dplyr", "corrplot", "ggplot2", "stringr", "tidyr", "gmapsdistance", "sf", "hms", "httr2", "jsonlite", "geosphere")

install.packages(packages)
library("tidycensus")
library("tidyplots")
library("dplyr")
library("corrplot")
library("ggplot2")
library("stringr")
library("tidyr")
library("gmapsdistance")
library("sf")
library("hms")
library("httr2")
library("jsonlite")
library("geosphere")

#set working directory
wd <- setwd("/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project")

####________Initial Data Generation and Model Set-up_______________####

#calling the census API -- enter your own Census API key here
census_api_key("[enter API Key Here]")

counties <- c("New York County", "Kings County")

NYC_block_group <- get_acs(
  state = "New York",
  county = counties,
  geography = "block_group",
  variables = "B19013_001",
  geometry = TRUE,
  year = 2024)

NYC_block_group <- select(
  NYC_block_group,
  GEOID,
  NAME,
  geometry
)

NYC_block_group$borough <-
  ifelse(str_detect(NYC_block_group$NAME, "New York County") == TRUE, "Manhattan",
                 ifelse (str_detect(NYC_block_group$NAME, "Kings County") == TRUE, "Brooklyn", "")
         )

latlong <- as.data.frame(read.csv("LAT LONG Centers.csv"))

NYC_block_group <- NYC_block_group %>%
  left_join(x = NYC_block_group, y = latlong, by = c("NAME" = "NAME"))

#correcting for two points that are throwing off results

NYC_block_group$Latitude[NYC_block_group$NAME == "Block Group 1; Census Tract 175; Kings County; New York"] <- 40.65891880170836
NYC_block_group$Longitude[NYC_block_group$NAME == "Block Group 1; Census Tract 175; Kings County; New York"] <- -73.99473108800204
NYC_block_group$Latitude[NYC_block_group$NAME == "Block Group 0; Census Tract 79; New York County; New York"] <- 40.739995639780574
NYC_block_group$Longitude[NYC_block_group$NAME == "Block Group 0; Census Tract 79; New York County; New York"] <- -74.0109112413195

#removing a block group that exists in water
NYC_block_group <- NYC_block_group[!(NYC_block_group$NAME %in% "Block Group 0; Census Tract 702.03; Kings County; New York"),]

for (x in 1:nrow(NYC_block_group)){
  origin = c(NYC_block_group$Longitude[x], NYC_block_group$Latitude[x])
  destination = c(-73.9990279, 40.7380517)
  NYC_block_group$Linear_Distance_to_Campus_PMC[x] = distHaversine(origin, destination) 
}

for (x in 1:nrow(NYC_block_group)){
  origin = c(NYC_block_group$Longitude[x], NYC_block_group$Latitude[x])
  destination = c(-73.96438773273321, 40.69126569792713)
  NYC_block_group$Linear_Distance_to_Campus_BK[x] = distHaversine(origin, destination)
}

land_water <- read.csv("land_water.csv")
land_water <- select(land_water, NAME, land_water)

NYC_block_group <- NYC_block_group %>%
  left_join(x = NYC_block_group, y = land_water, by = c("NAME" = "NAME"))

point_BK <- data_frame(40.69126569792713, -73.96438773273321)
colnames(point_BK) <- c("latitude","longitude")
point_PMC <- data_frame(40.7380517, -73.9990279)
colnames(point_PMC) <- c("latitude","longitude")

point_BK <- st_as_sf(point_BK, coords = c("longitude", "latitude"), crs = 4326)
point_PMC <- st_as_sf(point_PMC, coords = c("longitude", "latitude"), crs = 4326)

####________Data Analysis_______________####

PMC_man_sample_1 <- read.csv("PMC_manhattan_weekday_sample_1.csv")
PMC_man_sample_2 <- read.csv("PMC_manhattan_weekday_sample_2.csv")
PMC_man_sample_3 <- read.csv("PMC_manhattan_weekday_sample_3.csv")
PMC_man_sample_4 <- read.csv("PMC_manhattan_weekend_sample.csv")

PMC_bk_sample_1 <- read.csv("PMC_brooklyn_weekday_sample_1.csv")
PMC_bk_sample_2 <- read.csv("PMC_brooklyn_weekday_sample_2.csv")
PMC_bk_sample_3 <- read.csv("PMC_brooklyn_weekday_sample_3.csv")
PMC_bk_sample_4 <- read.csv("PMC_brooklyn_weekend_sample.csv")

BMB_man_sample_1 <- read.csv("BK_manhattan_weekday_sample_1.csv")
BMB_man_sample_2 <- read.csv("BK_manhattan_weekday_sample_2.csv")
BMB_man_sample_3 <- read.csv("BK_manhattan_weekday_sample_3.csv")
BMB_man_sample_4 <- read.csv("BK_manhattan_weekend_sample.csv")

BMB_bk_sample_1 <- read.csv("BK_brooklyn_weekday_sample_1.csv")
BMB_bk_sample_2 <- read.csv("BK_brooklyn_weekday_sample_2.csv")
BMB_bk_sample_3 <- read.csv("BK_brooklyn_weekday_sample_3.csv")
BMB_bk_sample_4 <- read.csv("BK_brooklyn_weekend_sample.csv")

PMC_man_sample_1$destination = "Pratt Manhattan Campus"
PMC_man_sample_2$destination = "Pratt Manhattan Campus"
PMC_man_sample_3$destination = "Pratt Manhattan Campus"
PMC_man_sample_4$destination = "Pratt Manhattan Campus"

PMC_bk_sample_1$destination = "Pratt Manhattan Campus"
PMC_bk_sample_2$destination = "Pratt Manhattan Campus"
PMC_bk_sample_3$destination = "Pratt Manhattan Campus"
PMC_bk_sample_4$destination = "Pratt Manhattan Campus"

BMB_man_sample_1$destination = "Pratt Brooklyn Campus - Main Building"
BMB_man_sample_2$destination = "Pratt Brooklyn Campus - Main Building"
BMB_man_sample_3$destination = "Pratt Brooklyn Campus - Main Building"
BMB_man_sample_4$destination = "Pratt Brooklyn Campus - Main Building"

BMB_bk_sample_1$destination = "Pratt Brooklyn Campus - Main Building"
BMB_bk_sample_2$destination = "Pratt Brooklyn Campus - Main Building"
BMB_bk_sample_3$destination = "Pratt Brooklyn Campus - Main Building"
BMB_bk_sample_4$destination = "Pratt Brooklyn Campus - Main Building"


PMC_man_sample_1_CAR <- select(PMC_man_sample_1,
                               NAME,
                               destination,
                               duration_traffic_CAR)
PMC_man_sample_2_CAR <- select(PMC_man_sample_2,
                               NAME,
                               destination,
                               duration_traffic_CAR)
PMC_man_sample_3_CAR <- select(PMC_man_sample_3,
                               NAME,
                               destination,
                               duration_traffic_CAR)
PMC_man_sample_4_CAR <- select(PMC_man_sample_4,
                               NAME,
                               destination,
                               duration_traffic_CAR)
PMC_man_sample_BICYCLE <- select(PMC_man_sample_1,
                                 NAME,
                                 destination,
                                 duration_traffic_BICYCLE)

PMC_bk_sample_1_CAR <- select(PMC_bk_sample_1,
                              NAME,
                              destination,
                              duration_traffic_CAR)
PMC_bk_sample_2_CAR <- select(PMC_bk_sample_2,
                              NAME,
                              destination,
                              duration_traffic_CAR)
PMC_bk_sample_3_CAR <- select(PMC_bk_sample_3,
                              NAME,
                              destination,
                              duration_traffic_CAR)
PMC_bk_sample_4_CAR <- select(PMC_bk_sample_4,
                              NAME,
                              destination,
                              duration_traffic_CAR)
PMC_bk_sample_BICYCLE <- select(PMC_bk_sample_1,
                                NAME,
                                destination,
                                duration_traffic_BICYCLE)

BMB_man_sample_1_CAR <- select(BMB_man_sample_1,
                               NAME,
                               destination,
                               duration_traffic_CAR)
BMB_man_sample_2_CAR <- select(BMB_man_sample_2,
                               NAME,
                               destination,
                               duration_traffic_CAR)
BMB_man_sample_3_CAR <- select(BMB_man_sample_3,
                               NAME,
                               destination,
                               duration_traffic_CAR)
BMB_man_sample_4_CAR <- select(BMB_man_sample_4,
                               NAME,
                               destination,
                               duration_traffic_CAR)
BMB_man_sample_BICYCLE <- select(BMB_man_sample_1,
                                 NAME,
                                 destination,
                                 duration_traffic_BICYCLE)

BMB_bk_sample_1_CAR <- select(BMB_bk_sample_1,
                              NAME,
                              destination,
                              duration_traffic_CAR)
BMB_bk_sample_2_CAR <- select(BMB_bk_sample_2,
                              NAME,
                              destination,
                              duration_traffic_CAR)
BMB_bk_sample_3_CAR <- select(BMB_bk_sample_3,
                              NAME,
                              destination,
                              duration_traffic_CAR)
BMB_bk_sample_4_CAR <- select(BMB_bk_sample_4,
                              NAME,
                              destination,
                              duration_traffic_CAR)
BMB_bk_sample_BICYCLE <- select(BMB_bk_sample_1,
                                NAME,
                                destination,
                                duration_traffic_BICYCLE)

bike_sample_all <- bind_rows(
  PMC_man_sample_BICYCLE,
  PMC_bk_sample_BICYCLE,
  BMB_man_sample_BICYCLE,
  BMB_bk_sample_BICYCLE
)

sample_all <- bind_rows(
  PMC_man_sample_1_CAR,
  PMC_man_sample_2_CAR,
  PMC_man_sample_3_CAR,
  PMC_man_sample_4_CAR,
  PMC_bk_sample_1_CAR,
  PMC_bk_sample_2_CAR,
  PMC_bk_sample_3_CAR,
  PMC_bk_sample_4_CAR,
  BMB_man_sample_1_CAR,
  BMB_man_sample_2_CAR,
  BMB_man_sample_3_CAR,
  BMB_man_sample_4_CAR,
  BMB_bk_sample_1_CAR,
  BMB_bk_sample_2_CAR,
  BMB_bk_sample_3_CAR,
  BMB_bk_sample_4_CAR
)

sample_all <- sample_all %>%
  left_join(x = sample_all, y = bike_sample_all, by = c("NAME" = "NAME", "destination" = "destination"))

sample_all$duration_traffic_CAR_withwalk <- if_else (sample_all$destination == "Pratt Manhattan Campus", sample_all$duration_traffic_CAR + 120, sample_all$duration_traffic_CAR + 300)

sample_all_summarized <- sample_all %>%
  group_by(NAME, destination, duration_traffic_BICYCLE) %>%
  summarize(car_average = round(mean(duration_traffic_CAR_withwalk), digits = 0))

borough_all <- NYC_block_group %>%
  left_join(x = NYC_block_group, y = sample_all_summarized, by = c("NAME" = "NAME"))

borough_all$car_average <- borough_all$car_average / 60 #convert to minutes
borough_all$duration_traffic_BICYCLE <- borough_all$duration_traffic_BICYCLE / 60 #convert to minutes
borough_all$Linear_Distance_to_Campus_PMC <- as.numeric(borough_all$Linear_Distance_to_Campus_PMC) * 0.0006213712 #convert linear distance from meters to miles
borough_all$Linear_Distance_to_Campus_BK <- as.numeric(borough_all$Linear_Distance_to_Campus_BK) * 0.0006213712 #convert linear distance from meters to miles
borough_all$rate_diff <- (borough_all$car_average - borough_all$duration_traffic_BICYCLE) / borough_all$car_average #percent difference between bike and car average


borough_all <- na.omit(borough_all)

to_BK <- borough_all %>%
  filter(destination == "Pratt Brooklyn Campus - Main Building")

to_MAN <- borough_all %>%
  filter(destination == "Pratt Manhattan Campus")

to_bk_map <- ggplot() + 
  geom_sf(data = to_BK, aes(fill = rate_diff)) + 
  geom_sf(data = point_BK, color = "black", size = 3) + 
  geom_sf(data = point_BK, color = "green", size = 2) + 
  scale_fill_viridis_c(option = "magma") + 
  labs(title="Travel to Pratt Brooklyn Campus", fill = "Rate Diff") +
  theme_bw() + 
  theme(,
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        panel.grid = element_blank(),
        panel.border = element_blank()
  )

to_bk_map

to_man_map <- ggplot() + 
  geom_sf(data = to_MAN, aes(fill = rate_diff)) + 
  geom_sf(data = point_PMC, color = "black", size = 3) + 
  geom_sf(data = point_PMC, color = "green", size = 2) + 
  scale_fill_viridis_c(option = "magma") + 
  labs(title="Travel to Pratt Manhattan Campus", fill = "Rate Diff") +
  theme_bw() + 
  theme(,
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        panel.grid = element_blank(),
        panel.border = element_blank()
        )

to_man_map

to_bk_lrm <- ggplot(data = to_BK) +
  aes(x = Linear_Distance_to_Campus_BK, y = rate_diff, color = borough, alpha = .5) +
  geom_point() + 
  theme_bw() + 
  labs(x = "Linear Distance to Pratt Brooklyn Campus (Miles)", y = "Rate Difference (Percent)") +
  guides(alpha = "none") +
  scale_x_continuous(breaks = seq(0, 12, by = 1)) + 
  scale_y_continuous(breaks = seq(-2, 1, by = .25)) + 
  geom_smooth(method = "lm", color = "red", se=FALSE, linewidth = 1) + 
  scale_color_manual(name = "Borough Origin", 
                     labels = c("Brooklyn", "Manhattan"), 
                     values=c("#FB8861FF", "#51127CFF"))
  

to_bk_lrm

to_man_lrm <- ggplot(data = to_MAN) +
  aes(x = Linear_Distance_to_Campus_PMC, y = rate_diff, color = borough, alpha = .5) +
  geom_point() + 
  theme_bw() + 
  labs(x = "Linear Distance to Pratt Manhattan Campus (Miles)", y = "Rate Difference (Percent)") +
  guides(alpha = "none") +
  scale_x_continuous(breaks = seq(0, 12, by = 1)) + 
  scale_y_continuous(breaks = seq(-2, 1, by = .25)) + 
  geom_smooth(method = "lm", color = "red", se=FALSE, linewidth = 1) + 
  scale_color_manual(name = "Borough Origin", 
                     labels = c("Brooklyn", "Manhattan"), 
                     values=c("#FB8861FF", "#51127CFF"))

to_man_lrm

to_BK_summarized <- to_BK %>%
  group_by(rounded_distance = round(Linear_Distance_to_Campus_BK)) %>%
  summarize(average_rate_diff = round(mean(rate_diff), 2), count = n())
to_BK_summarized$underZero = ifelse(to_BK_summarized$average_rate_diff < 0, 1, 0)

to_MAN_summarized <- to_MAN %>%
  group_by(rounded_distance = round(Linear_Distance_to_Campus_PMC)) %>%
  summarize(average_rate_diff = round(mean(rate_diff), 2), count = n())

to_MAN_summarized$underZero = ifelse(to_MAN_summarized$average_rate_diff < 0, 1, 0)

to_bk_hist <- ggplot(data = to_BK_summarized) +
  geom_col(aes(x = rounded_distance, y= count, fill = average_rate_diff)) +
  labs(x = "Linear Distance to Pratt Brooklyn Campus (Miles)", y = "Trip Origin (Count)", fill = "Rate Diff") +
  scale_x_continuous(breaks = seq(0, 20, by = 1)) + 
  scale_y_continuous(breaks = seq(0, 1000, by = 50)) + 
  scale_fill_viridis_c(option = "magma") +
  geom_label(aes(x = rounded_distance, y= count, label = scales::number(average_rate_diff, accuracy = .01), color = ifelse(underZero == 1, "green", "red")),  fontface = "bold", size = 4, vjust = -0.1, show.legend = FALSE) +
  theme_bw() + 
  guides(alpha = "none")

to_bk_hist

to_man_hist <- ggplot(data = to_MAN_summarized) +
  geom_col(aes(x = rounded_distance, y= count, fill = average_rate_diff)) +
  labs(x = "Linear Distance to Pratt Manhattan Campus (Miles)", y = "Trip Origin (Count)", fill = "Rate Diff") +
  scale_x_continuous(breaks = seq(0, 20, by = 1)) + 
  scale_y_continuous(breaks = seq(0, 1000, by = 50)) + 
  scale_fill_viridis_c(option = "magma") +
  geom_label(aes(x = rounded_distance, y= count, label = scales::number(average_rate_diff, accuracy = .01), color = ifelse(underZero == 1, "green", "red")), fontface = "bold", size = 4, vjust = -0.1, show.legend = FALSE) +
  theme_bw() + 
  guides(alpha = "none")

to_man_hist

cor.test(x = to_MAN$Linear_Distance_to_Campus_PMC, y = to_MAN$rate_diff, method = "pearson", , conf.level = 0.95)
cor.test(x = to_BK$Linear_Distance_to_Campus_BK, y = to_BK$rate_diff, method = "pearson", , conf.level = 0.95)

model_MAN <- lm(rate_diff ~ Linear_Distance_to_Campus_PMC, data=borough_all)
summary(model_MAN)

model_MAN_intercept <- coef(model_MAN)[1]
model_MAN_log <- coef(model_MAN)[2]

model_BK <- lm(rate_diff ~ Linear_Distance_to_Campus_BK, data=borough_all)
summary(model_BK)

model_BK_intercept <- coef(model_BK)[1]
model_BK_log <- coef(model_BK)[2]

####________Data Generation_______________####

# manhattan_bg <- NYC_block_group %>%
  #filter(borough == "Manhattan")

# brooklyn_bg <- NYC_block_group %>%
  #filter(borough == "Brooklyn")

####________Verify if the block group centroid is on land or in water_______________####

# NYC_block_group$land_water <- ""
# for (i in 1:nrow(NYC_block_group)){
#     x = NYC_block_group$Latitude[i]
#     y = NYC_block_group$Longitude[i]
#     coor <- request(paste0("https://api.isitwater.com/v1/locations/water?lat=", x, "&lon=", y)) %>%
#       req_headers(Authorization = "Bearer [enter API Key Here]") %>% 
#       req_perform()
#     NYC_block_group$land_water[i] = resp_body_json(coor)$features[[1]]
#   if (i%%100 == 0) {
#     Sys.sleep(30)
#     print(paste0(i, "/", nrow(NYC_block_group) ))
#   }
# }

#land_water <- read.csv("land_water.csv")
#land_water <- select(land_water, NAME, land_water)



####________Generating Random Dates and Times for Trials_______________####

# bank_holidays_27 <- data.frame(
#   holiday = c(
#     "New Year's Day", 
#     "Dr. Martin Luther King, Jr. Day", 
#     "Washington's Birthday (Presidents’ Day)", 
#     "Memorial Day", 
#     "Juneteeenth", 
#     "Independence Day", 
#     "Labor Day", 
#     "Columbus Day/Indigenous People's Day", 
#     "Veterans’ Day", 
#     "Thanksgiving Day", 
#     "Christmas Day"),
#   date =c(
#     "2027-01-01", 
#     "2027-01-18", 
#     "2027-02-15", 
#     "2027-05-31", 
#     "2027-06-19", 
#     "2027-07-04", 
#     "2027-09-06", 
#     "2027-10-11", 
#     "2027-11-11", 
#     "2027-11-25", 
#     "2027-12-25")
# )
# 
# bank_holidays_27 <- bank_holidays_27 %>%
#   mutate(date = as.Date(date))
# 
# sample_dates_unfiltered <- data.frame(
#   date = c(as.Date("2027-01-01")),
#   day = c("Holiday")
# )
# 
# rush_hour_times <- data.frame(
#   time = c(as_hms("06:00:00"))
# )
# 
# i = as.Date("2027-01-02")
# 
# while (i < as.Date("2028-01-01")) {
#   x = i
#   y = ifelse(i %in% bank_holidays_27$date, "Holiday", weekdays(x))
#   sample_dates_unfiltered <- add_row(sample_dates_unfiltered, 
#                                      date = x, day = y)
#   i = i + 1
# }
# 
# i = as_hms("06:01:00")
# 
# while (i < as_hms("10:00:00")) {
#   rush_hour_times <- add_row(rush_hour_times,
#                              time = i)
#   i = i + 60
# }
# 
# Weekday_sample <- sample_dates_unfiltered %>%
#   filter(day != "Saturday" & day != "Sunday" & day != "Holiday")
# 
# Weekend_sample <- sample_dates_unfiltered %>%
#   filter(day == "Saturday" | day == "Sunday")
# 
# manhattan_bg$WeekdaySample_1 = ""
# manhattan_bg$WeekdaySample_2 = ""
# manhattan_bg$WeekdaySample_3 = ""
# manhattan_bg$WeekendSample = ""
# 
# sampleColumnNames <- data.frame(c("manhattan_bg$WeekdaySample_1", "manhattan_bg$WeekdaySample_2", "manhattan_bg$WeekdaySample_3", "manhattan_bg$WeekendSample"),
#                                 c("weekday", "weekday", "weekday", "weekend"))
# colnames(sampleColumnNames) <- c("sample", "type")
# 
# for (x in 1:nrow(sampleColumnNames)){
#   
#   var <- paste0(as.character(sampleColumnNames$sample[x]), "[i] = sample")
#   
#   if (sampleColumnNames$type[x] == "weekday"){
#     
#     i = 1
#     
#     while (i <= length(manhattan_bg$NAME)) {
#       random_1 = sample(1:length(Weekday_sample$date), 1)
#       random_2 = sample(1:length(rush_hour_times$time), 1)
#       x <- Weekday_sample$date[random_1]
#       y <- rush_hour_times$time[random_2]
#       sample <- as.character(as.POSIXct(paste(x, y, "EST")))
#       eval(parse(text = var))
#       
#       i = i + 1
#     }
#   } else if (sampleColumnNames$type[x] == "weekend"){
#     
#     i = 1
#     
#     while (i <= length(manhattan_bg$NAME)) {
#       random_1 = sample(1:length(Weekend_sample$date), 1)
#       random_2 = sample(1:length(rush_hour_times$time), 1)
#       x <- Weekend_sample$date[random_1]
#       y <- rush_hour_times$time[random_2]
#       sample <- as.character(as.POSIXct(paste(x, y, "EST")))
#       eval(parse(text = var))
#       
#       i = i + 1
#     }
#   } else {
#     
#     i = 1
#     
#     while (i <= length(manhattan_bg$NAME)) {
#       sample <- NA
#       eval(parse(text = var))
#       
#       i = i + 1
#     }
#   }
# }
# 
# brooklyn_bg$WeekdaySample_1 = ""
# brooklyn_bg$WeekdaySample_2 = ""
# brooklyn_bg$WeekdaySample_3 = ""
# brooklyn_bg$WeekendSample = ""
# 
# sampleColumnNames <- data.frame(c("brooklyn_bg$WeekdaySample_1", "brooklyn_bg$WeekdaySample_2", "brooklyn_bg$WeekdaySample_3", "brooklyn_bg$WeekendSample"),
#                                 c("weekday", "weekday", "weekday", "weekend"))
# colnames(sampleColumnNames) <- c("sample", "type")
# 
# for (x in 1:nrow(sampleColumnNames)){
#   
#   var <- paste0(as.character(sampleColumnNames$sample[x]), "[i] = sample")
#   
#   if (sampleColumnNames$type[x] == "weekday"){
#     
#     i = 1
#     
#     while (i <= length(brooklyn_bg$NAME)) {
#       random_1 = sample(1:length(Weekday_sample$date), 1)
#       random_2 = sample(1:length(rush_hour_times$time), 1)
#       x <- Weekday_sample$date[random_1]
#       y <- rush_hour_times$time[random_2]
#       sample <- as.character(as.POSIXct(paste(x, y, "EST")))
#       eval(parse(text = var))
#       
#       i = i + 1
#     }
#   } else if (sampleColumnNames$type[x] == "weekend"){
#     
#     i = 1
#     
#     while (i <= length(brooklyn_bg$NAME)) {
#       random_1 = sample(1:length(Weekend_sample$date), 1)
#       random_2 = sample(1:length(rush_hour_times$time), 1)
#       x <- Weekend_sample$date[random_1]
#       y <- rush_hour_times$time[random_2]
#       sample <- as.character(as.POSIXct(paste(x, y, "EST")))
#       eval(parse(text = var))
#       
#       i = i + 1
#     }
#   } else {
#     
#     i = 1
#     
#     while (i <= length(brooklyn_bg$NAME)) {
#       sample <- NA
#       eval(parse(text = var))
#       
#       i = i + 1
#     }
#   }
# }

####________1. Data generation for PMC trips within Manhattan_______________####

#PMC_manhattan_weekday_sample_1 <- select(
#  manhattan_bg, 
#  GEOID,
#  NAME, 
#  Latitude, 
#  Longitude,
#  land_water,
#  WeekdaySample_1
#)

#PMC_manhattan_weekday_sample_1$origin_CAR = ""
#PMC_manhattan_weekday_sample_1$destination_CAR = ""
#PMC_manhattan_weekday_sample_1$mode_CAR = ""
#PMC_manhattan_weekday_sample_1$status_CAR = ""
#PMC_manhattan_weekday_sample_1$distance_text_CAR = ""
#PMC_manhattan_weekday_sample_1$distance_value_CAR = ""
#PMC_manhattan_weekday_sample_1$duration_base_CAR = ""
#PMC_manhattan_weekday_sample_1$duration_traffic_CAR = ""
#PMC_manhattan_weekday_sample_1$origin_BICYCLE = ""
#PMC_manhattan_weekday_sample_1$destination_BICYCLE = ""
#PMC_manhattan_weekday_sample_1$mode_BICYCLE = ""
#PMC_manhattan_weekday_sample_1$status_BICYCLE = ""
#PMC_manhattan_weekday_sample_1$distance_text_BICYCLE = ""
#PMC_manhattan_weekday_sample_1$distance_value_BICYCLE = ""
#PMC_manhattan_weekday_sample_1$duration_base_BICYCLE = ""
#PMC_manhattan_weekday_sample_1$duration_traffic_BICYCLE = ""

#PMC_manhattan_weekday_sample_2 <- select(
#  manhattan_bg, 
#  GEOID,
#  NAME, 
#  Latitude, 
#  Longitude,
#  land_water,
#  WeekdaySample_2
#)

#PMC_manhattan_weekday_sample_2$origin_CAR = ""
#PMC_manhattan_weekday_sample_2$destination_CAR = ""
#PMC_manhattan_weekday_sample_2$mode_CAR = ""
#PMC_manhattan_weekday_sample_2$status_CAR = ""
#PMC_manhattan_weekday_sample_2$distance_text_CAR = ""
#PMC_manhattan_weekday_sample_2$distance_value_CAR = ""
#PMC_manhattan_weekday_sample_2$duration_base_CAR = ""
#PMC_manhattan_weekday_sample_2$duration_traffic_CAR = ""

#PMC_manhattan_weekday_sample_3 <- select(
  #manhattan_bg, 
  #GEOID,
  #NAME, 
  #Latitude, 
  #Longitude,
  #land_water,
  #WeekdaySample_3
#)

#PMC_manhattan_weekday_sample_3$origin_CAR = ""
#PMC_manhattan_weekday_sample_3$destination_CAR = ""
#PMC_manhattan_weekday_sample_3$mode_CAR = ""
#PMC_manhattan_weekday_sample_3$status_CAR = ""
#PMC_manhattan_weekday_sample_3$distance_text_CAR = ""
#PMC_manhattan_weekday_sample_3$distance_value_CAR = ""
#PMC_manhattan_weekday_sample_3$duration_base_CAR = ""
#PMC_manhattan_weekday_sample_3$duration_traffic_CAR = ""

#PMC_manhattan_weekend_sample <- select(
#  manhattan_bg, 
#  GEOID,
#  NAME, 
#  Latitude, 
#  Longitude,
#  land_water,
#  WeekendSample
#)

#PMC_manhattan_weekend_sample$origin_CAR = ""
#PMC_manhattan_weekend_sample$destination_CAR = ""
#PMC_manhattan_weekend_sample$mode_CAR = ""
#PMC_manhattan_weekend_sample$status_CAR = ""
#PMC_manhattan_weekend_sample$distance_text_CAR = ""
#PMC_manhattan_weekend_sample$distance_value_CAR = ""
#PMC_manhattan_weekend_sample$duration_base_CAR = ""
#PMC_manhattan_weekend_sample$duration_traffic_CAR = ""

#for (x in 1:nrow(PMC_manhattan_weekday_sample_1)){
  #if (x%%30 == 0) {
  #  Sys.sleep(30)
  #  print(paste0(x, "/", nrow(PMC_manhattan_weekday_sample_1)))
  #}
  #if (PMC_manhattan_weekday_sample_1$land_water[x] != "ocean"){
  #origin = paste0(PMC_manhattan_weekday_sample_1$Latitude[x], ", ", PMC_manhattan_weekday_sample_1$Longitude[x])
  #destination_parking = "40.738518, -73.998837"
  #destination_PMC = "40.7380517, -73.9990279"
  #trial <- distance_routes(origin = origin,
  #           destination = destination_parking,
  #           mode = "DRIVE",
  #           departure = as.POSIXct(PMC_manhattan_weekday_sample_1$WeekdaySample_1[x], tz = "America/New_York"),
  #           traffic_model = "BEST_GUESS",
  #           key = "[enter API Key Here]")
  
  #results <- data.frame(trial)
  
  #PMC_manhattan_weekday_sample_1$origin_CAR[x] = unlist(results[1])
  #PMC_manhattan_weekday_sample_1$destination_CAR[x] = unlist(results[2])
  #PMC_manhattan_weekday_sample_1$mode_CAR[x] = unlist(results[3])
  #PMC_manhattan_weekday_sample_1$status_CAR[x] = unlist(results[4])
  #PMC_manhattan_weekday_sample_1$distance_text_CAR[x] = unlist(results[5])  
  #PMC_manhattan_weekday_sample_1$distance_value_CAR[x] = unlist(results[6])
  #PMC_manhattan_weekday_sample_1$duration_base_CAR[x] = unlist(results[7])
  #PMC_manhattan_weekday_sample_1$duration_traffic_CAR[x] = unlist(results[8])
  
  #trial <- distance_routes(origin = origin,
  #                         destination = destination_PMC,
  #                         mode = "BICYCLE",
  #                         departure = as.POSIXct(PMC_manhattan_weekday_sample_1$WeekdaySample_1[x], tz = "America/New_York"),
  #                         key = "[enter API Key Here]")
  
  #results <- data.frame(trial)
  
  #PMC_manhattan_weekday_sample_1$origin_BICYCLE[x] = unlist(results[1])
  #PMC_manhattan_weekday_sample_1$destination_BICYCLE[x] = unlist(results[2])
  #PMC_manhattan_weekday_sample_1$mode_BICYCLE[x] = unlist(results[3])
  #PMC_manhattan_weekday_sample_1$status_BICYCLE[x] = unlist(results[4])
  #PMC_manhattan_weekday_sample_1$distance_text_BICYCLE[x] = unlist(results[5])  
  #PMC_manhattan_weekday_sample_1$distance_value_BICYCLE[x] = unlist(results[6])
  #PMC_manhattan_weekday_sample_1$duration_base_BICYCLE[x] = unlist(results[7])
  #PMC_manhattan_weekday_sample_1$duration_traffic_BICYCLE[x] = unlist(results[8])
  
#  }
#}
#PMC_manhattan_weekday_sample_1 <- PMC_manhattan_weekday_sample_1 %>%
#  st_drop_geometry()
#write.csv(PMC_manhattan_weekday_sample_1, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/PMC_manhattan_weekday_sample_1_correction.csv", row.names = FALSE)


#for (x in 1:nrow(PMC_manhattan_weekday_sample_2)){
  #if (x%%30 == 0) {
  #  Sys.sleep(30)
  #  print(paste0(x, "/", nrow(PMC_manhattan_weekday_sample_2)))
  #}
  #if (PMC_manhattan_weekday_sample_2$land_water[x] != "ocean"){
    #origin = paste0(PMC_manhattan_weekday_sample_2$Latitude[x], ", ", PMC_manhattan_weekday_sample_2$Longitude[x])
    #destination_parking = "40.738518, -73.998837"
    #destination_PMC = "40.7380517, -73.9990279"
    #trial <- distance_routes(origin = origin,
    #                         destination = destination_parking,
    #                         mode = "DRIVE",
    #                         departure = as.POSIXct(PMC_manhattan_weekday_sample_2$WeekdaySample_2[x], tz = "America/New_York"),
    #                         traffic_model = "BEST_GUESS",
    #                         key = "[enter API Key Here]")
    
    #results <- data.frame(trial)
    
    #PMC_manhattan_weekday_sample_2$origin_CAR[x] = unlist(results[1])
    #PMC_manhattan_weekday_sample_2$destination_CAR[x] = unlist(results[2])
    #PMC_manhattan_weekday_sample_2$mode_CAR[x] = unlist(results[3])
    #PMC_manhattan_weekday_sample_2$status_CAR[x] = unlist(results[4])
    #PMC_manhattan_weekday_sample_2$distance_text_CAR[x] = unlist(results[5])  
    #PMC_manhattan_weekday_sample_2$distance_value_CAR[x] = unlist(results[6])
    #PMC_manhattan_weekday_sample_2$duration_base_CAR[x] = unlist(results[7])
    #PMC_manhattan_weekday_sample_2$duration_traffic_CAR[x] = unlist(results[8])
#  }
#}
#PMC_manhattan_weekday_sample_2 <- PMC_manhattan_weekday_sample_2 %>%
#  st_drop_geometry()
#write.csv(PMC_manhattan_weekday_sample_2, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/PMC_manhattan_weekday_sample_2_correction.csv", row.names = FALSE)


#for (x in 1:nrow(PMC_manhattan_weekday_sample_3)){
  #if (x%%30 == 0) {
    #Sys.sleep(30)
    #print(paste0(x, "/", nrow(PMC_manhattan_weekday_sample_3)))
  #}
  #if (PMC_manhattan_weekday_sample_3$land_water[x] != "ocean"){
    #origin = paste0(PMC_manhattan_weekday_sample_3$Latitude[x], ", ", PMC_manhattan_weekday_sample_3$Longitude[x])
    #destination_parking = "40.738518, -73.998837"
    #destination_PMC = "40.7380517, -73.9990279"
    #trial <- distance_routes(origin = origin,
    #                         destination = destination_parking,
    #                         mode = "DRIVE",
    #                         departure = as.POSIXct(PMC_manhattan_weekday_sample_3$WeekdaySample_3[x], tz = "America/New_York"),
    #                         traffic_model = "BEST_GUESS",
    #                         key = "[enter API Key Here]")
    
    #results <- data.frame(trial)
    
    #PMC_manhattan_weekday_sample_3$origin_CAR[x] = unlist(results[1])
    #PMC_manhattan_weekday_sample_3$destination_CAR[x] = unlist(results[2])
    #PMC_manhattan_weekday_sample_3$mode_CAR[x] = unlist(results[3])
    #PMC_manhattan_weekday_sample_3$status_CAR[x] = unlist(results[4])
    #PMC_manhattan_weekday_sample_3$distance_text_CAR[x] = unlist(results[5])  
    #PMC_manhattan_weekday_sample_3$distance_value_CAR[x] = unlist(results[6])
    #PMC_manhattan_weekday_sample_3$duration_base_CAR[x] = unlist(results[7])
    #PMC_manhattan_weekday_sample_3$duration_traffic_CAR[x] = unlist(results[8])
#  }
#}
#PMC_manhattan_weekday_sample_3 <- PMC_manhattan_weekday_sample_3 %>%
#  st_drop_geometry()
#write.csv(PMC_manhattan_weekday_sample_3, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/PMC_manhattan_weekday_sample_3_correction.csv", row.names = FALSE)


#for (x in 1:nrow(PMC_manhattan_weekend_sample)){
  #if (x%%30 == 0) {
  #  Sys.sleep(30)
  #  print(paste0(x, "/", nrow(PMC_manhattan_weekend_sample)))
  #}
  #if (PMC_manhattan_weekend_sample$land_water[x] != "ocean"){
    #origin = paste0(PMC_manhattan_weekend_sample$Latitude[x], ", ", PMC_manhattan_weekend_sample$Longitude[x])
    #destination_parking = "40.738518, -73.998837"
    #destination_PMC = "40.7380517, -73.9990279"
    #trial <- distance_routes(origin = origin,
    #                        destination = destination_parking,
    #                        mode = "DRIVE",
    #                        departure = as.POSIXct(PMC_manhattan_weekend_sample$WeekendSample[x], tz = "America/New_York"),
    #                        traffic_model = "BEST_GUESS",
    #                        key = "[enter API Key Here]")
    
    #results <- data.frame(trial)
    
    #PMC_manhattan_weekend_sample$origin_CAR[x] = unlist(results[1])
    #PMC_manhattan_weekend_sample$destination_CAR[x] = unlist(results[2])
    #PMC_manhattan_weekend_sample$mode_CAR[x] = unlist(results[3])
    #PMC_manhattan_weekend_sample$status_CAR[x] = unlist(results[4])
    #PMC_manhattan_weekend_sample$distance_text_CAR[x] = unlist(results[5])  
    #PMC_manhattan_weekend_sample$distance_value_CAR[x] = unlist(results[6])
    #PMC_manhattan_weekend_sample$duration_base_CAR[x] = unlist(results[7])
    #PMC_manhattan_weekend_sample$duration_traffic_CAR[x] = unlist(results[8])
#  }
#}

#PMC_manhattan_weekend_sample <- PMC_manhattan_weekend_sample %>%
#  st_drop_geometry()
#write.csv(PMC_manhattan_weekend_sample, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/PMC_manhattan_weekend_sample_correction.csv", row.names = FALSE)
 
####________2. Data generation for PMC trips from Brooklyn_______________####

#PMC_brooklyn_weekday_sample_1 <- select(
#  brooklyn_bg, 
#  GEOID,
#  NAME, 
#  Latitude, 
#  Longitude,
#  land_water,
#  WeekdaySample_1
#)

#PMC_brooklyn_weekday_sample_1$origin_CAR = ""
#PMC_brooklyn_weekday_sample_1$destination_CAR = ""
#PMC_brooklyn_weekday_sample_1$mode_CAR = ""
#PMC_brooklyn_weekday_sample_1$status_CAR = ""
#PMC_brooklyn_weekday_sample_1$distance_text_CAR = ""
#PMC_brooklyn_weekday_sample_1$distance_value_CAR = ""
#PMC_brooklyn_weekday_sample_1$duration_base_CAR = ""
#PMC_brooklyn_weekday_sample_1$duration_traffic_CAR = ""
#PMC_brooklyn_weekday_sample_1$origin_BICYCLE = ""
#PMC_brooklyn_weekday_sample_1$destination_BICYCLE = ""
#PMC_brooklyn_weekday_sample_1$mode_BICYCLE = ""
#PMC_brooklyn_weekday_sample_1$status_BICYCLE = ""
#PMC_brooklyn_weekday_sample_1$distance_text_BICYCLE = ""
#PMC_brooklyn_weekday_sample_1$distance_value_BICYCLE = ""
#PMC_brooklyn_weekday_sample_1$duration_base_BICYCLE = ""
#PMC_brooklyn_weekday_sample_1$duration_traffic_BICYCLE = ""

#PMC_brooklyn_weekday_sample_2 <- select(
#  brooklyn_bg, 
#  GEOID,
#  NAME, 
#  Latitude, 
#  Longitude,
#  land_water,
#  WeekdaySample_2
#)

#PMC_brooklyn_weekday_sample_2$origin_CAR = ""
#PMC_brooklyn_weekday_sample_2$destination_CAR = ""
#PMC_brooklyn_weekday_sample_2$mode_CAR = ""
#PMC_brooklyn_weekday_sample_2$status_CAR = ""
#PMC_brooklyn_weekday_sample_2$distance_text_CAR = ""
#PMC_brooklyn_weekday_sample_2$distance_value_CAR = ""
#PMC_brooklyn_weekday_sample_2$duration_base_CAR = ""
#PMC_brooklyn_weekday_sample_2$duration_traffic_CAR = ""

#PMC_brooklyn_weekday_sample_3 <- select(
#brooklyn_bg, 
#GEOID,
#NAME, 
#Latitude, 
#Longitude,
#land_water,
#WeekdaySample_3
#)

#PMC_brooklyn_weekday_sample_3$origin_CAR = ""
#PMC_brooklyn_weekday_sample_3$destination_CAR = ""
#PMC_brooklyn_weekday_sample_3$mode_CAR = ""
#PMC_brooklyn_weekday_sample_3$status_CAR = ""
#PMC_brooklyn_weekday_sample_3$distance_text_CAR = ""
#PMC_brooklyn_weekday_sample_3$distance_value_CAR = ""
#PMC_brooklyn_weekday_sample_3$duration_base_CAR = ""
#PMC_brooklyn_weekday_sample_3$duration_traffic_CAR = ""

#PMC_brooklyn_weekend_sample <- select(
#  brooklyn_bg, 
#  GEOID,
#  NAME, 
#  Latitude, 
#  Longitude,
#  land_water,
#  WeekendSample
#)

#PMC_brooklyn_weekend_sample$origin_CAR = ""
#PMC_brooklyn_weekend_sample$destination_CAR = ""
#PMC_brooklyn_weekend_sample$mode_CAR = ""
#PMC_brooklyn_weekend_sample$status_CAR = ""
#PMC_brooklyn_weekend_sample$distance_text_CAR = ""
#PMC_brooklyn_weekend_sample$distance_value_CAR = ""
#PMC_brooklyn_weekend_sample$duration_base_CAR = ""
#PMC_brooklyn_weekend_sample$duration_traffic_CAR = ""

#for (x in 1:nrow(PMC_brooklyn_weekday_sample_1)){
#if (x%%30 == 0) {
#  Sys.sleep(30)
#  print(paste0(x, "/", nrow(PMC_brooklyn_weekday_sample_1)))
#}
#if (PMC_brooklyn_weekday_sample_1$land_water[x] != "ocean"){
#origin = paste0(PMC_brooklyn_weekday_sample_1$Latitude[x], ", ", PMC_brooklyn_weekday_sample_1$Longitude[x])
#destination_parking = "40.738518, -73.998837"
#destination_PMC = "40.7380517, -73.9990279"
#trial <- distance_routes(origin = origin,
#           destination = destination_parking,
#           mode = "DRIVE",
#           departure = as.POSIXct(PMC_brooklyn_weekday_sample_1$WeekdaySample_1[x], tz = "America/New_York"),
#           traffic_model = "BEST_GUESS",
#           key = "[enter API Key Here]")

#results <- data.frame(trial)

#PMC_brooklyn_weekday_sample_1$origin_CAR[x] = unlist(results[1])
#PMC_brooklyn_weekday_sample_1$destination_CAR[x] = unlist(results[2])
#PMC_brooklyn_weekday_sample_1$mode_CAR[x] = unlist(results[3])
#PMC_brooklyn_weekday_sample_1$status_CAR[x] = unlist(results[4])
#PMC_brooklyn_weekday_sample_1$distance_text_CAR[x] = unlist(results[5])  
#PMC_brooklyn_weekday_sample_1$distance_value_CAR[x] = unlist(results[6])
#PMC_brooklyn_weekday_sample_1$duration_base_CAR[x] = unlist(results[7])
#PMC_brooklyn_weekday_sample_1$duration_traffic_CAR[x] = unlist(results[8])

#trial <- distance_routes(origin = origin,
#                         destination = destination_PMC,
#                         mode = "BICYCLE",
#                         departure = as.POSIXct(PMC_brooklyn_weekday_sample_1$WeekdaySample_1[x], tz = "America/New_York"),
#                         key = "[enter API Key Here]")

#results <- data.frame(trial)

#PMC_brooklyn_weekday_sample_1$origin_BICYCLE[x] = unlist(results[1])
#PMC_brooklyn_weekday_sample_1$destination_BICYCLE[x] = unlist(results[2])
#PMC_brooklyn_weekday_sample_1$mode_BICYCLE[x] = unlist(results[3])
#PMC_brooklyn_weekday_sample_1$status_BICYCLE[x] = unlist(results[4])
#PMC_brooklyn_weekday_sample_1$distance_text_BICYCLE[x] = unlist(results[5])  
#PMC_brooklyn_weekday_sample_1$distance_value_BICYCLE[x] = unlist(results[6])
#PMC_brooklyn_weekday_sample_1$duration_base_BICYCLE[x] = unlist(results[7])
#PMC_brooklyn_weekday_sample_1$duration_traffic_BICYCLE[x] = unlist(results[8])

#  }
#}
#PMC_brooklyn_weekday_sample_1 <- PMC_brooklyn_weekday_sample_1 %>%
#  st_drop_geometry()
#write.csv(PMC_brooklyn_weekday_sample_1, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/PMC_brooklyn_weekday_sample_1_correction.csv", row.names = FALSE)


#for (x in 1:nrow(PMC_brooklyn_weekday_sample_2)){
#if (x%%30 == 0) {
#  Sys.sleep(30)
#  print(paste0(x, "/", nrow(PMC_brooklyn_weekday_sample_2)))
#}
#if (PMC_brooklyn_weekday_sample_2$land_water[x] != "ocean"){
#origin = paste0(PMC_brooklyn_weekday_sample_2$Latitude[x], ", ", PMC_brooklyn_weekday_sample_2$Longitude[x])
#destination_parking = "40.738518, -73.998837"
#destination_PMC = "40.7380517, -73.9990279"
#trial <- distance_routes(origin = origin,
#                         destination = destination_parking,
#                         mode = "DRIVE",
#                         departure = as.POSIXct(PMC_brooklyn_weekday_sample_2$WeekdaySample_2[x], tz = "America/New_York"),
#                         traffic_model = "BEST_GUESS",
#                         key = "[enter API Key Here]")

#results <- data.frame(trial)

#PMC_brooklyn_weekday_sample_2$origin_CAR[x] = unlist(results[1])
#PMC_brooklyn_weekday_sample_2$destination_CAR[x] = unlist(results[2])
#PMC_brooklyn_weekday_sample_2$mode_CAR[x] = unlist(results[3])
#PMC_brooklyn_weekday_sample_2$status_CAR[x] = unlist(results[4])
#PMC_brooklyn_weekday_sample_2$distance_text_CAR[x] = unlist(results[5])  
#PMC_brooklyn_weekday_sample_2$distance_value_CAR[x] = unlist(results[6])
#PMC_brooklyn_weekday_sample_2$duration_base_CAR[x] = unlist(results[7])
#PMC_brooklyn_weekday_sample_2$duration_traffic_CAR[x] = unlist(results[8])
#  }
#}
#PMC_brooklyn_weekday_sample_2 <- PMC_brooklyn_weekday_sample_2 %>%
#  st_drop_geometry()
#write.csv(PMC_brooklyn_weekday_sample_2, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/PMC_brooklyn_weekday_sample_2_correction.csv", row.names = FALSE)


#for (x in 1:nrow(PMC_brooklyn_weekday_sample_3)){
#if (x%%30 == 0) {
#Sys.sleep(30)
#print(paste0(x, "/", nrow(PMC_brooklyn_weekday_sample_3)))
#}
#if (PMC_brooklyn_weekday_sample_3$land_water[x] != "ocean"){
#origin = paste0(PMC_brooklyn_weekday_sample_3$Latitude[x], ", ", PMC_brooklyn_weekday_sample_3$Longitude[x])
#destination_parking = "40.738518, -73.998837"
#destination_PMC = "40.7380517, -73.9990279"
#trial <- distance_routes(origin = origin,
#                         destination = destination_parking,
#                         mode = "DRIVE",
#                         departure = as.POSIXct(PMC_brooklyn_weekday_sample_3$WeekdaySample_3[x], tz = "America/New_York"),
#                         traffic_model = "BEST_GUESS",
#                         key = "[enter API Key Here]")

#results <- data.frame(trial)

#PMC_brooklyn_weekday_sample_3$origin_CAR[x] = unlist(results[1])
#PMC_brooklyn_weekday_sample_3$destination_CAR[x] = unlist(results[2])
#PMC_brooklyn_weekday_sample_3$mode_CAR[x] = unlist(results[3])
#PMC_brooklyn_weekday_sample_3$status_CAR[x] = unlist(results[4])
#PMC_brooklyn_weekday_sample_3$distance_text_CAR[x] = unlist(results[5])  
#PMC_brooklyn_weekday_sample_3$distance_value_CAR[x] = unlist(results[6])
#PMC_brooklyn_weekday_sample_3$duration_base_CAR[x] = unlist(results[7])
#PMC_brooklyn_weekday_sample_3$duration_traffic_CAR[x] = unlist(results[8])
#  }
#}
#PMC_brooklyn_weekday_sample_3 <- PMC_brooklyn_weekday_sample_3 %>%
#  st_drop_geometry()
#write.csv(PMC_brooklyn_weekday_sample_3, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/PMC_brooklyn_weekday_sample_3_correction.csv", row.names = FALSE)


#for (x in 1:nrow(PMC_brooklyn_weekend_sample)){
#if (x%%30 == 0) {
#  Sys.sleep(30)
#  print(paste0(x, "/", nrow(PMC_brooklyn_weekend_sample)))
#}
#if (PMC_brooklyn_weekend_sample$land_water[x] != "ocean"){
#origin = paste0(PMC_brooklyn_weekend_sample$Latitude[x], ", ", PMC_brooklyn_weekend_sample$Longitude[x])
#destination_parking = "40.738518, -73.998837"
#destination_PMC = "40.7380517, -73.9990279"
#trial <- distance_routes(origin = origin,
#                        destination = destination_parking,
#                        mode = "DRIVE",
#                        departure = as.POSIXct(PMC_brooklyn_weekend_sample$WeekendSample[x], tz = "America/New_York"),
#                        traffic_model = "BEST_GUESS",
#                        key = "[enter API Key Here]")

#results <- data.frame(trial)

#PMC_brooklyn_weekend_sample$origin_CAR[x] = unlist(results[1])
#PMC_brooklyn_weekend_sample$destination_CAR[x] = unlist(results[2])
#PMC_brooklyn_weekend_sample$mode_CAR[x] = unlist(results[3])
#PMC_brooklyn_weekend_sample$status_CAR[x] = unlist(results[4])
#PMC_brooklyn_weekend_sample$distance_text_CAR[x] = unlist(results[5])  
#PMC_brooklyn_weekend_sample$distance_value_CAR[x] = unlist(results[6])
#PMC_brooklyn_weekend_sample$duration_base_CAR[x] = unlist(results[7])
#PMC_brooklyn_weekend_sample$duration_traffic_CAR[x] = unlist(results[8])
#  }
#}

#PMC_brooklyn_weekend_sample <- PMC_brooklyn_weekend_sample %>%
#  st_drop_geometry()
#write.csv(PMC_brooklyn_weekend_sample, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/PMC_brooklyn_weekend_sample_correction.csv", row.names = FALSE)

####________3. Data generation for Brookyln Campus trips from Manhattan_______________####


# BK_manhattan_weekday_sample_1 <- select(
#   manhattan_bg, 
#   GEOID,
#   NAME, 
#   Latitude, 
#   Longitude,
#   land_water,
#   WeekdaySample_1
# )
# 
# BK_manhattan_weekday_sample_1$origin_CAR = ""
# BK_manhattan_weekday_sample_1$destination_CAR = ""
# BK_manhattan_weekday_sample_1$mode_CAR = ""
# BK_manhattan_weekday_sample_1$status_CAR = ""
# BK_manhattan_weekday_sample_1$distance_text_CAR = ""
# BK_manhattan_weekday_sample_1$distance_value_CAR = ""
# BK_manhattan_weekday_sample_1$duration_base_CAR = ""
# BK_manhattan_weekday_sample_1$duration_traffic_CAR = ""
# BK_manhattan_weekday_sample_1$origin_BICYCLE = ""
# BK_manhattan_weekday_sample_1$destination_BICYCLE = ""
# BK_manhattan_weekday_sample_1$mode_BICYCLE = ""
# BK_manhattan_weekday_sample_1$status_BICYCLE = ""
# BK_manhattan_weekday_sample_1$distance_text_BICYCLE = ""
# BK_manhattan_weekday_sample_1$distance_value_BICYCLE = ""
# BK_manhattan_weekday_sample_1$duration_base_BICYCLE = ""
# BK_manhattan_weekday_sample_1$duration_traffic_BICYCLE = ""
# 
# BK_manhattan_weekday_sample_2 <- select(
#   manhattan_bg, 
#   GEOID,
#   NAME, 
#   Latitude, 
#   Longitude,
#   land_water,
#   WeekdaySample_2
# )
# 
# BK_manhattan_weekday_sample_2$origin_CAR = ""
# BK_manhattan_weekday_sample_2$destination_CAR = ""
# BK_manhattan_weekday_sample_2$mode_CAR = ""
# BK_manhattan_weekday_sample_2$status_CAR = ""
# BK_manhattan_weekday_sample_2$distance_text_CAR = ""
# BK_manhattan_weekday_sample_2$distance_value_CAR = ""
# BK_manhattan_weekday_sample_2$duration_base_CAR = ""
# BK_manhattan_weekday_sample_2$duration_traffic_CAR = ""
# 
# BK_manhattan_weekday_sample_3 <- select(
#   manhattan_bg, 
#   GEOID,
#   NAME, 
#   Latitude, 
#   Longitude,
#   land_water,
#   WeekdaySample_3
# )
# 
# BK_manhattan_weekday_sample_3$origin_CAR = ""
# BK_manhattan_weekday_sample_3$destination_CAR = ""
# BK_manhattan_weekday_sample_3$mode_CAR = ""
# BK_manhattan_weekday_sample_3$status_CAR = ""
# BK_manhattan_weekday_sample_3$distance_text_CAR = ""
# BK_manhattan_weekday_sample_3$distance_value_CAR = ""
# BK_manhattan_weekday_sample_3$duration_base_CAR = ""
# BK_manhattan_weekday_sample_3$duration_traffic_CAR = ""
# 
# BK_manhattan_weekend_sample <- select(
#   manhattan_bg, 
#   GEOID,
#   NAME, 
#   Latitude, 
#   Longitude,
#   land_water,
#   WeekendSample
# )
# 
# BK_manhattan_weekend_sample$origin_CAR = ""
# BK_manhattan_weekend_sample$destination_CAR = ""
# BK_manhattan_weekend_sample$mode_CAR = ""
# BK_manhattan_weekend_sample$status_CAR = ""
# BK_manhattan_weekend_sample$distance_text_CAR = ""
# BK_manhattan_weekend_sample$distance_value_CAR = ""
# BK_manhattan_weekend_sample$duration_base_CAR = ""
# BK_manhattan_weekend_sample$duration_traffic_CAR = ""
# 
# for (x in 1:nrow(BK_manhattan_weekday_sample_1)){
#   if (x%%30 == 0) {
#     Sys.sleep(30)
#     print(paste0("BK_manhattan_weekday_sample_1 ", x, "/", nrow(BK_manhattan_weekday_sample_1)))
#   }
#   if (BK_manhattan_weekday_sample_1$land_water[x] != "ocean"){
#     origin = paste0(BK_manhattan_weekday_sample_1$Latitude[x], ", ", BK_manhattan_weekday_sample_1$Longitude[x])
#     destination_parking = "40.69178992146322, -73.96118475321039"
#     destination_BK = "40.69126569792713, -73.96438773273321"
#     trial <- distance_routes(origin = origin,
#                              destination = destination_parking,
#                              mode = "DRIVE",
#                              departure = as.POSIXct(BK_manhattan_weekday_sample_1$WeekdaySample_1[x], tz = "America/New_York"),
#                              traffic_model = "BEST_GUESS",
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_manhattan_weekday_sample_1$origin_CAR[x] = unlist(results[1])
#     BK_manhattan_weekday_sample_1$destination_CAR[x] = unlist(results[2])
#     BK_manhattan_weekday_sample_1$mode_CAR[x] = unlist(results[3])
#     BK_manhattan_weekday_sample_1$status_CAR[x] = unlist(results[4])
#     BK_manhattan_weekday_sample_1$distance_text_CAR[x] = unlist(results[5])  
#     BK_manhattan_weekday_sample_1$distance_value_CAR[x] = unlist(results[6])
#     BK_manhattan_weekday_sample_1$duration_base_CAR[x] = unlist(results[7])
#     BK_manhattan_weekday_sample_1$duration_traffic_CAR[x] = unlist(results[8])
#     
#     trial <- distance_routes(origin = origin,
#                              destination = destination_BK,
#                              mode = "BICYCLE",
#                              departure = as.POSIXct(BK_manhattan_weekday_sample_1$WeekdaySample_1[x], tz = "America/New_York"),
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_manhattan_weekday_sample_1$origin_BICYCLE[x] = unlist(results[1])
#     BK_manhattan_weekday_sample_1$destination_BICYCLE[x] = unlist(results[2])
#     BK_manhattan_weekday_sample_1$mode_BICYCLE[x] = unlist(results[3])
#     BK_manhattan_weekday_sample_1$status_BICYCLE[x] = unlist(results[4])
#     BK_manhattan_weekday_sample_1$distance_text_BICYCLE[x] = unlist(results[5])  
#     BK_manhattan_weekday_sample_1$distance_value_BICYCLE[x] = unlist(results[6])
#     BK_manhattan_weekday_sample_1$duration_base_BICYCLE[x] = unlist(results[7])
#     BK_manhattan_weekday_sample_1$duration_traffic_BICYCLE[x] = unlist(results[8])
#     
#   }
# }
# BK_manhattan_weekday_sample_1 <- BK_manhattan_weekday_sample_1 %>%
#   st_drop_geometry()
# write.csv(BK_manhattan_weekday_sample_1, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/BK_manhattan_weekday_sample_1_correction.csv", row.names = FALSE)
# 
# 
# for (x in 1:nrow(BK_manhattan_weekday_sample_2)){
#   if (x%%30 == 0) {
#     Sys.sleep(30)
#     print(paste0("BK_manhattan_weekday_sample_2 ", x, "/", nrow(BK_manhattan_weekday_sample_2)))
#   }
#   if (BK_manhattan_weekday_sample_2$land_water[x] != "ocean"){
#     origin = paste0(BK_manhattan_weekday_sample_2$Latitude[x], ", ", BK_manhattan_weekday_sample_2$Longitude[x])
#     destination_parking = "40.69178992146322, -73.96118475321039"
#     destination_BK = "40.69126569792713, -73.96438773273321"
#     trial <- distance_routes(origin = origin,
#                              destination = destination_parking,
#                              mode = "DRIVE",
#                              departure = as.POSIXct(BK_manhattan_weekday_sample_2$WeekdaySample_2[x], tz = "America/New_York"),
#                              traffic_model = "BEST_GUESS",
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_manhattan_weekday_sample_2$origin_CAR[x] = unlist(results[1])
#     BK_manhattan_weekday_sample_2$destination_CAR[x] = unlist(results[2])
#     BK_manhattan_weekday_sample_2$mode_CAR[x] = unlist(results[3])
#     BK_manhattan_weekday_sample_2$status_CAR[x] = unlist(results[4])
#     BK_manhattan_weekday_sample_2$distance_text_CAR[x] = unlist(results[5])  
#     BK_manhattan_weekday_sample_2$distance_value_CAR[x] = unlist(results[6])
#     BK_manhattan_weekday_sample_2$duration_base_CAR[x] = unlist(results[7])
#     BK_manhattan_weekday_sample_2$duration_traffic_CAR[x] = unlist(results[8])
#   }
# }
# BK_manhattan_weekday_sample_2 <- BK_manhattan_weekday_sample_2 %>%
#   st_drop_geometry()
# write.csv(BK_manhattan_weekday_sample_2, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/BK_manhattan_weekday_sample_2_correction.csv", row.names = FALSE)
# 
# 
# for (x in 1:nrow(BK_manhattan_weekday_sample_3)){
#   if (x%%30 == 0) {
#     Sys.sleep(30)
#     print(paste0("BK_manhattan_weekday_sample_3 ", x, "/", nrow(BK_manhattan_weekday_sample_3)))
#   }
#   if (BK_manhattan_weekday_sample_3$land_water[x] != "ocean"){
#     origin = paste0(BK_manhattan_weekday_sample_3$Latitude[x], ", ", BK_manhattan_weekday_sample_3$Longitude[x])
#     destination_parking = "40.69178992146322, -73.96118475321039"
#     destination_BK = "40.69126569792713, -73.96438773273321"
#     trial <- distance_routes(origin = origin,
#                              destination = destination_parking,
#                              mode = "DRIVE",
#                              departure = as.POSIXct(BK_manhattan_weekday_sample_3$WeekdaySample_3[x], tz = "America/New_York"),
#                              traffic_model = "BEST_GUESS",
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_manhattan_weekday_sample_3$origin_CAR[x] = unlist(results[1])
#     BK_manhattan_weekday_sample_3$destination_CAR[x] = unlist(results[2])
#     BK_manhattan_weekday_sample_3$mode_CAR[x] = unlist(results[3])
#     BK_manhattan_weekday_sample_3$status_CAR[x] = unlist(results[4])
#     BK_manhattan_weekday_sample_3$distance_text_CAR[x] = unlist(results[5])  
#     BK_manhattan_weekday_sample_3$distance_value_CAR[x] = unlist(results[6])
#     BK_manhattan_weekday_sample_3$duration_base_CAR[x] = unlist(results[7])
#     BK_manhattan_weekday_sample_3$duration_traffic_CAR[x] = unlist(results[8])
#   }
# }
# BK_manhattan_weekday_sample_3 <- BK_manhattan_weekday_sample_3 %>%
#   st_drop_geometry()
# write.csv(BK_manhattan_weekday_sample_3, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/BK_manhattan_weekday_sample_3_correction.csv", row.names = FALSE)
# 
# 
# for (x in 1:nrow(BK_manhattan_weekend_sample)){
#   if (x%%30 == 0) {
#     Sys.sleep(30)
#     print(paste0("BK_manhattan_weekend_sample ", x, "/", nrow(BK_manhattan_weekend_sample)))
#   }
#   if (BK_manhattan_weekend_sample$land_water[x] != "ocean"){
#     origin = paste0(BK_manhattan_weekend_sample$Latitude[x], ", ", BK_manhattan_weekend_sample$Longitude[x])
#     destination_parking = "40.69178992146322, -73.96118475321039"
#     destination_BK = "40.69126569792713, -73.96438773273321"
#     trial <- distance_routes(origin = origin,
#                              destination = destination_parking,
#                              mode = "DRIVE",
#                              departure = as.POSIXct(BK_manhattan_weekend_sample$WeekendSample[x], tz = "America/New_York"),
#                              traffic_model = "BEST_GUESS",
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_manhattan_weekend_sample$origin_CAR[x] = unlist(results[1])
#     BK_manhattan_weekend_sample$destination_CAR[x] = unlist(results[2])
#     BK_manhattan_weekend_sample$mode_CAR[x] = unlist(results[3])
#     BK_manhattan_weekend_sample$status_CAR[x] = unlist(results[4])
#     BK_manhattan_weekend_sample$distance_text_CAR[x] = unlist(results[5])  
#     BK_manhattan_weekend_sample$distance_value_CAR[x] = unlist(results[6])
#     BK_manhattan_weekend_sample$duration_base_CAR[x] = unlist(results[7])
#     BK_manhattan_weekend_sample$duration_traffic_CAR[x] = unlist(results[8])
#   }
# }
# 
# BK_manhattan_weekend_sample <- BK_manhattan_weekend_sample %>%
#   st_drop_geometry()
# write.csv(BK_manhattan_weekend_sample, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/BK_manhattan_weekend_sample_correction.csv", row.names = FALSE)
# 
# 
# 
# 
# ####________4. Data generation for Brookyln Campus trips within Brooklyn_______________####
# 
# BK_brooklyn_weekday_sample_1 <- select(
#   brooklyn_bg, 
#   GEOID,
#   NAME, 
#   Latitude, 
#   Longitude,
#   land_water,
#   WeekdaySample_1
# )
# 
# BK_brooklyn_weekday_sample_1$origin_CAR = ""
# BK_brooklyn_weekday_sample_1$destination_CAR = ""
# BK_brooklyn_weekday_sample_1$mode_CAR = ""
# BK_brooklyn_weekday_sample_1$status_CAR = ""
# BK_brooklyn_weekday_sample_1$distance_text_CAR = ""
# BK_brooklyn_weekday_sample_1$distance_value_CAR = ""
# BK_brooklyn_weekday_sample_1$duration_base_CAR = ""
# BK_brooklyn_weekday_sample_1$duration_traffic_CAR = ""
# BK_brooklyn_weekday_sample_1$origin_BICYCLE = ""
# BK_brooklyn_weekday_sample_1$destination_BICYCLE = ""
# BK_brooklyn_weekday_sample_1$mode_BICYCLE = ""
# BK_brooklyn_weekday_sample_1$status_BICYCLE = ""
# BK_brooklyn_weekday_sample_1$distance_text_BICYCLE = ""
# BK_brooklyn_weekday_sample_1$distance_value_BICYCLE = ""
# BK_brooklyn_weekday_sample_1$duration_base_BICYCLE = ""
# BK_brooklyn_weekday_sample_1$duration_traffic_BICYCLE = ""
# 
# BK_brooklyn_weekday_sample_2 <- select(
#   brooklyn_bg, 
#   GEOID,
#   NAME, 
#   Latitude, 
#   Longitude,
#   land_water,
#   WeekdaySample_2
# )
# 
# BK_brooklyn_weekday_sample_2$origin_CAR = ""
# BK_brooklyn_weekday_sample_2$destination_CAR = ""
# BK_brooklyn_weekday_sample_2$mode_CAR = ""
# BK_brooklyn_weekday_sample_2$status_CAR = ""
# BK_brooklyn_weekday_sample_2$distance_text_CAR = ""
# BK_brooklyn_weekday_sample_2$distance_value_CAR = ""
# BK_brooklyn_weekday_sample_2$duration_base_CAR = ""
# BK_brooklyn_weekday_sample_2$duration_traffic_CAR = ""
# 
# BK_brooklyn_weekday_sample_3 <- select(
#   brooklyn_bg, 
#   GEOID,
#   NAME, 
#   Latitude, 
#   Longitude,
#   land_water,
#   WeekdaySample_3
# )
# 
# BK_brooklyn_weekday_sample_3$origin_CAR = ""
# BK_brooklyn_weekday_sample_3$destination_CAR = ""
# BK_brooklyn_weekday_sample_3$mode_CAR = ""
# BK_brooklyn_weekday_sample_3$status_CAR = ""
# BK_brooklyn_weekday_sample_3$distance_text_CAR = ""
# BK_brooklyn_weekday_sample_3$distance_value_CAR = ""
# BK_brooklyn_weekday_sample_3$duration_base_CAR = ""
# BK_brooklyn_weekday_sample_3$duration_traffic_CAR = ""
# 
# BK_brooklyn_weekend_sample <- select(
#   brooklyn_bg, 
#   GEOID,
#   NAME, 
#   Latitude, 
#   Longitude,
#   land_water,
#   WeekendSample
# )
# 
# BK_brooklyn_weekend_sample$origin_CAR = ""
# BK_brooklyn_weekend_sample$destination_CAR = ""
# BK_brooklyn_weekend_sample$mode_CAR = ""
# BK_brooklyn_weekend_sample$status_CAR = ""
# BK_brooklyn_weekend_sample$distance_text_CAR = ""
# BK_brooklyn_weekend_sample$distance_value_CAR = ""
# BK_brooklyn_weekend_sample$duration_base_CAR = ""
# BK_brooklyn_weekend_sample$duration_traffic_CAR = ""
# 
# for (x in 1:nrow(BK_brooklyn_weekday_sample_1)){
#   if (x%%30 == 0) {
#     Sys.sleep(30)
#     print(paste0("BK_brooklyn_weekday_sample_1 ", x, "/", nrow(BK_brooklyn_weekday_sample_1)))
#   }
#   if (BK_brooklyn_weekday_sample_1$land_water[x] != "ocean"){
#     origin = paste0(BK_brooklyn_weekday_sample_1$Latitude[x], ", ", BK_brooklyn_weekday_sample_1$Longitude[x])
#     destination_parking = "40.69178992146322, -73.96118475321039"
#     destination_BK = "40.69126569792713, -73.96438773273321"
#     trial <- distance_routes(origin = origin,
#                              destination = destination_parking,
#                              mode = "DRIVE",
#                              departure = as.POSIXct(BK_brooklyn_weekday_sample_1$WeekdaySample_1[x], tz = "America/New_York"),
#                              traffic_model = "BEST_GUESS",
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_brooklyn_weekday_sample_1$origin_CAR[x] = unlist(results[1])
#     BK_brooklyn_weekday_sample_1$destination_CAR[x] = unlist(results[2])
#     BK_brooklyn_weekday_sample_1$mode_CAR[x] = unlist(results[3])
#     BK_brooklyn_weekday_sample_1$status_CAR[x] = unlist(results[4])
#     BK_brooklyn_weekday_sample_1$distance_text_CAR[x] = unlist(results[5])  
#     BK_brooklyn_weekday_sample_1$distance_value_CAR[x] = unlist(results[6])
#     BK_brooklyn_weekday_sample_1$duration_base_CAR[x] = unlist(results[7])
#     BK_brooklyn_weekday_sample_1$duration_traffic_CAR[x] = unlist(results[8])
#     
#     trial <- distance_routes(origin = origin,
#                              destination = destination_BK,
#                              mode = "BICYCLE",
#                              departure = as.POSIXct(BK_brooklyn_weekday_sample_1$WeekdaySample_1[x], tz = "America/New_York"),
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_brooklyn_weekday_sample_1$origin_BICYCLE[x] = unlist(results[1])
#     BK_brooklyn_weekday_sample_1$destination_BICYCLE[x] = unlist(results[2])
#     BK_brooklyn_weekday_sample_1$mode_BICYCLE[x] = unlist(results[3])
#     BK_brooklyn_weekday_sample_1$status_BICYCLE[x] = unlist(results[4])
#     BK_brooklyn_weekday_sample_1$distance_text_BICYCLE[x] = unlist(results[5])  
#     BK_brooklyn_weekday_sample_1$distance_value_BICYCLE[x] = unlist(results[6])
#     BK_brooklyn_weekday_sample_1$duration_base_BICYCLE[x] = unlist(results[7])
#     BK_brooklyn_weekday_sample_1$duration_traffic_BICYCLE[x] = unlist(results[8])
#     
#   }
# }
# BK_brooklyn_weekday_sample_1 <- BK_brooklyn_weekday_sample_1 %>%
#   st_drop_geometry()
# write.csv(BK_brooklyn_weekday_sample_1, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/BK_brooklyn_weekday_sample_1_correction.csv", row.names = FALSE)
# 
# 
# for (x in 1:nrow(BK_brooklyn_weekday_sample_2)){
#   if (x%%30 == 0) {
#     Sys.sleep(30)
#     print(paste0("BK_brooklyn_weekday_sample_2 ", x, "/", nrow(BK_brooklyn_weekday_sample_2)))
#   }
#   if (BK_brooklyn_weekday_sample_2$land_water[x] != "ocean"){
#     origin = paste0(BK_brooklyn_weekday_sample_2$Latitude[x], ", ", BK_brooklyn_weekday_sample_2$Longitude[x])
#     destination_parking = "40.69178992146322, -73.96118475321039"
#     destination_BK = "40.69126569792713, -73.96438773273321"
#     trial <- distance_routes(origin = origin,
#                              destination = destination_parking,
#                              mode = "DRIVE",
#                              departure = as.POSIXct(BK_brooklyn_weekday_sample_2$WeekdaySample_2[x], tz = "America/New_York"),
#                              traffic_model = "BEST_GUESS",
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_brooklyn_weekday_sample_2$origin_CAR[x] = unlist(results[1])
#     BK_brooklyn_weekday_sample_2$destination_CAR[x] = unlist(results[2])
#     BK_brooklyn_weekday_sample_2$mode_CAR[x] = unlist(results[3])
#     BK_brooklyn_weekday_sample_2$status_CAR[x] = unlist(results[4])
#     BK_brooklyn_weekday_sample_2$distance_text_CAR[x] = unlist(results[5])  
#     BK_brooklyn_weekday_sample_2$distance_value_CAR[x] = unlist(results[6])
#     BK_brooklyn_weekday_sample_2$duration_base_CAR[x] = unlist(results[7])
#     BK_brooklyn_weekday_sample_2$duration_traffic_CAR[x] = unlist(results[8])
#   }
# }
# BK_brooklyn_weekday_sample_2 <- BK_brooklyn_weekday_sample_2 %>%
#   st_drop_geometry()
# write.csv(BK_brooklyn_weekday_sample_2, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/BK_brooklyn_weekday_sample_2_correction.csv", row.names = FALSE)
# 
# 
# for (x in 1:nrow(BK_brooklyn_weekday_sample_3)){
#   if (x%%30 == 0) {
#     Sys.sleep(30)
#     print(paste0("BK_brooklyn_weekday_sample_3 ", x, "/", nrow(BK_brooklyn_weekday_sample_3)))
#   }
#   if (BK_brooklyn_weekday_sample_3$land_water[x] != "ocean"){
#     origin = paste0(BK_brooklyn_weekday_sample_3$Latitude[x], ", ", BK_brooklyn_weekday_sample_3$Longitude[x])
#     destination_parking = "40.69178992146322, -73.96118475321039"
#     destination_BK = "40.69126569792713, -73.96438773273321"
#     trial <- distance_routes(origin = origin,
#                              destination = destination_parking,
#                              mode = "DRIVE",
#                              departure = as.POSIXct(BK_brooklyn_weekday_sample_3$WeekdaySample_3[x], tz = "America/New_York"),
#                              traffic_model = "BEST_GUESS",
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_brooklyn_weekday_sample_3$origin_CAR[x] = unlist(results[1])
#     BK_brooklyn_weekday_sample_3$destination_CAR[x] = unlist(results[2])
#     BK_brooklyn_weekday_sample_3$mode_CAR[x] = unlist(results[3])
#     BK_brooklyn_weekday_sample_3$status_CAR[x] = unlist(results[4])
#     BK_brooklyn_weekday_sample_3$distance_text_CAR[x] = unlist(results[5])  
#     BK_brooklyn_weekday_sample_3$distance_value_CAR[x] = unlist(results[6])
#     BK_brooklyn_weekday_sample_3$duration_base_CAR[x] = unlist(results[7])
#     BK_brooklyn_weekday_sample_3$duration_traffic_CAR[x] = unlist(results[8])
#   }
# }
# BK_brooklyn_weekday_sample_3 <- BK_brooklyn_weekday_sample_3 %>%
#   st_drop_geometry()
# write.csv(BK_brooklyn_weekday_sample_3, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/BK_brooklyn_weekday_sample_3_correction.csv", row.names = FALSE)
# 
# 
# for (x in 1:nrow(BK_brooklyn_weekend_sample)){
#   if (x%%30 == 0) {
#     Sys.sleep(30)
#     print(paste0("BK_brooklyn_weekend_sample", x, "/", nrow(BK_brooklyn_weekend_sample)))
#   }
#   if (BK_brooklyn_weekend_sample$land_water[x] != "ocean"){
#     origin = paste0(BK_brooklyn_weekend_sample$Latitude[x], ", ", BK_brooklyn_weekend_sample$Longitude[x])
#     destination_parking = "40.69178992146322, -73.96118475321039"
#     destination_BK = "40.69126569792713, -73.96438773273321"
#     trial <- distance_routes(origin = origin,
#                              destination = destination_parking,
#                              mode = "DRIVE",
#                              departure = as.POSIXct(BK_brooklyn_weekend_sample$WeekendSample[x], tz = "America/New_York"),
#                              traffic_model = "BEST_GUESS",
#                              key = "[enter API Key Here]")
#     
#     results <- data.frame(trial)
#     
#     BK_brooklyn_weekend_sample$origin_CAR[x] = unlist(results[1])
#     BK_brooklyn_weekend_sample$destination_CAR[x] = unlist(results[2])
#     BK_brooklyn_weekend_sample$mode_CAR[x] = unlist(results[3])
#     BK_brooklyn_weekend_sample$status_CAR[x] = unlist(results[4])
#     BK_brooklyn_weekend_sample$distance_text_CAR[x] = unlist(results[5])  
#     BK_brooklyn_weekend_sample$distance_value_CAR[x] = unlist(results[6])
#     BK_brooklyn_weekend_sample$duration_base_CAR[x] = unlist(results[7])
#     BK_brooklyn_weekend_sample$duration_traffic_CAR[x] = unlist(results[8])
#   }
# }
# 
# BK_brooklyn_weekend_sample <- BK_brooklyn_weekend_sample %>%
#   st_drop_geometry()
# write.csv(BK_brooklyn_weekend_sample, "/Users/danielpotterton/Documents/Intro to Statistics/Final Poster Project/BK_brooklyn_weekend_sample_correction.csv", row.names = FALSE)
# 
# 