original_data <- read.csv(file.choose())
raw_data <- original_data

# -------------------- PACKAGES AND LIBRARIES --------------------

packages <- c("readr", "dplyr", "stringr", "lubridate", "ggplot2")
not_installed <- packages[!vapply(packages, requireNamespace,logical(1), quietly = TRUE)]

if (length(not_installed) > 0) 
  {stop("Please install these packages first: ",paste(not_installed, collapse = ", "))}

library(readr)
library(dplyr)
library(stringr)
library(lubridate)
library(ggplot2)

# --------------------- PART 1: DATASET INVESTIGATION --------------------#

#-------- DATASET INVESTIGATION ---------------#

head(raw_data)      #first six rows
nrow(raw_data)      #number of rows
ncol(raw_data)      #number of columns
names(raw_data)     #column names
str(raw_data)       #datatype of each column
summary(raw_data)   #basic summary


#-------- INVESTIGATING MISSING VALUES ---------#

sum(is.na(raw_data))       #it gives the total number of missing values throughout the dataset
colSums(is.na(raw_data))   #colSums gives the sum of all the missing values per column


#-------- INVESTIGATING DUPLICATE RECORDS -------#

sum(duplicated(raw_data))
sum(duplicated(raw_data[c("year", "month", "day", "hour", "station")]))


#-------- INVESTIGATING STATION NAMES -----------#

unique(raw_data$station)  #it gives each distinct station name exactly as it appears in the dataset


#-------- INVESTIGATING TOTAL RECORDS PER STATION ------#

table(raw_data$station)   #it gives the number of records per station


#------ INVESTIGATING RANGES FOR CALENDAR VARIABLES ------#

range(raw_data$year, na.rm = TRUE)     #it gives the range for each calendar variables 
range(raw_data$month, na.rm = TRUE)
range(raw_data$day, na.rm = TRUE)
range(raw_data$hour, na.rm = TRUE)


#--------- INVESTIGATING INVALID HOUR VALUES ----------#

invalid_hour_flag <- is.na(raw_data$hour) | raw_data$hour < 0 | raw_data$hour > 23
unique(raw_data$hour[invalid_hour_flag])
sum(invalid_hour_flag, na.rm = TRUE)


#--------- DISPLAY RECORDS WITH INVALID HOUR VALUES ----------#

invalid_hour_records <- raw_data[invalid_hour_flag, ]  #display records with missing or out-of-range hours
head(invalid_hour_records, 10)


#----------- INVESTIGATING INVALID CALENDAR DATES -----------#

date_text <- sprintf("%04d-%02d-%02d", raw_data$year,raw_data$month, raw_data$day)
valid_date <- suppressWarnings(as.Date(date_text, format = "%Y-%m-%d"))
invalid_dates <- is.na(valid_date) | format(valid_date, "%Y-%m-%d") != date_text
invalid_dates[is.na(invalid_dates)] <- TRUE
sum(invalid_dates)


#--------- INVESTIGATING INVALID NEGATIVE TEMP VALUES ----------#

sum(raw_data$TEMP < 0, na.rm = TRUE) # Count negative temperature values
sum(raw_data$TEMP == -999, na.rm = TRUE) # Count the suspicious -999 placeholder
range(raw_data$TEMP, na.rm = TRUE) # Check the range of temperature values
summary(raw_data$TEMP) # Check temperature summary statistics


#----------- INVESTIGATING NEGATIVE POLLUTANT VALUES ------------#

pollutant_columns <- c("PM2.5", "PM10", "SO2", "NO2", "CO", "O3")
sapply(raw_data[pollutant_columns], function(x) {sum(x < 0, na.rm = TRUE)})


#-------------- INVESTIGATING WEATHER VARIABLES --------------#

weather_columns <- c("TEMP", "PRES", "DEWP", "RAIN", "WSPM")
sapply(raw_data[weather_columns], function(x) {sum(x < 0, na.rm = TRUE)})


#-------- FURTHER INVESTIGATION OF WEATHER VARIABLES ----------#

# 1.Atmospheric Pressure (PRES)
sum(raw_data$PRES <= 0, na.rm = TRUE) # Count zero or negative pressure values
range(raw_data$PRES, na.rm = TRUE) # Check pressure range
summary(raw_data$PRES) # Check pressure summary

# 2.Dew Point (DEWP)
sum(raw_data$DEWP < 0, na.rm = TRUE) # Count negative dew point values
sum(raw_data$DEWP == -999, na.rm = TRUE) # Count suspicious -999 values
range(raw_data$DEWP, na.rm = TRUE) # Check dew point range
summary(raw_data$DEWP) # Check dew point summary

# 3.Rainfall (RAIN)
sum(raw_data$RAIN < 0, na.rm = TRUE) # Count negative rainfall values
range(raw_data$RAIN, na.rm = TRUE) # Check rainfall range
summary(raw_data$RAIN) # Check rainfall summary

# 4.Wind Speed (WSPM)
sum(raw_data$WSPM < 0, na.rm = TRUE) # Count negative wind speed values
range(raw_data$WSPM, na.rm = TRUE)   # Check wind speed range
summary(raw_data$WSPM) # Check wind speed summary


#-------- DISPLAY NEGATIVE WIND SPEED VALUES --------#

raw_data$WSPM[raw_data$WSPM < 0]


#--------- INVESTIGATING WIND DIRECTIONS ------------#

unique(raw_data$wd)


#-------- INVESTIGATING PM2.5 SUMMARY STATISTICS --------#

summary(raw_data$PM2.5)


#-------- INVESTIGATING PM2.5 BY STATION --------#

aggregate(raw_data$PM2.5,by = list(Station = raw_data$station),FUN = mean,na.rm = TRUE)


#-------- MISSING PM2.5 VALUES BY STATION --------#

aggregate(is.na(raw_data$PM2.5),by = list(Station = raw_data$station),FUN = sum)


#-------- INVESTIGATING RECORDS PER YEAR --------#

table(raw_data$year)


#-------- SUMMARY STATISTICS OF OTHER POLLUTANTS --------#

summary(raw_data[c("PM10", "SO2", "NO2", "CO", "O3")])


#-------- INVESTIGATING PM2.5 AVERAGE BY MONTH --------#

aggregate(raw_data$PM2.5,by = list(Month = raw_data$month),FUN = mean,na.rm = TRUE)


#-------- CORRELATION BETWEEN POLLUTANTS --------#

cor(raw_data[c("PM2.5", "PM10", "SO2", "NO2", "CO", "O3")],use = "pairwise.complete.obs")



# ---------------------------- PART 2: DATASET CLEANING --------------------------------#

#---------- INITIAL DATA CHECKS ----------#

cat("--- Original Data ---")
cat("Rows:", nrow(raw_data))
cat("Columns:", ncol(raw_data))
cat("Missing cells:", sum(is.na(raw_data)))
cat("Exact duplicate rows:", sum(duplicated(raw_data)))
cat("Hour 25 records:", sum(raw_data$hour == 25, na.rm = TRUE))
cat("Negative wind-speed records:", sum(raw_data$WSPM < 0, na.rm = TRUE))


# Check required columns

needed_columns <- c("No", "year", "month", "day", "hour", "PM2.5","PM10", "SO2", "NO2", "CO", "O3", "TEMP",
                    "PRES", "DEWP", "RAIN", "wd", "WSPM", "station")

if (!all(needed_columns %in% names(raw_data))) {stop("One or more required columns are missing.")}


#---------- REMOVE EXACT DUPLICATE ROWS --------#

clean_data <- raw_data %>% distinct()
cat("--- After Duplicate Removal ---")
cat("Rows:", nrow(clean_data))
cat("Duplicate rows left:", sum(duplicated(clean_data)))
clean_data$TEMP[clean_data$TEMP == -999] <- NA


#---------- STANDARDISE STATION AND WIND LABELS --------#

clean_data$station <- str_to_title(str_to_lower(trimws(clean_data$station)))

clean_data$wd <- toupper(trimws(clean_data$wd))

stations_expected <- c("Dingling", "Dongsi", "Gucheng", "Huairou", "Wanliu")

cat("Station labels after standardisation:")
print(sort(unique(clean_data$station)))


# Valid wind directions

valid_wd <- c("N", "NNE", "NE", "ENE", "E", "ESE", "SE", "SSE",
              "S", "SSW", "SW", "WSW", "W", "WNW", "NW", "NNW")

bad_wd <- !is.na(clean_data$wd) & !(clean_data$wd %in% valid_wd)

clean_data$wd[bad_wd] <- NA_character_


#----------- CHECK DATES AND HOURS -----------#

clean_data$date <- make_date(clean_data$year,
                             clean_data$month,
                             clean_data$day)

clean_data$invalid_date <- is.na(clean_data$date)


# Identify invalid hours

clean_data$invalid_hour <- is.na(clean_data$hour) | clean_data$hour < 0 | clean_data$hour > 23

clean_data$hour[clean_data$invalid_hour] <- NA_integer_


# Create datetime for valid records only

clean_data$datetime <- as.POSIXct(rep(NA_character_, nrow(clean_data)),tz = "Asia/Shanghai")

valid_time <- !clean_data$invalid_date & !clean_data$invalid_hour

clean_data$datetime[valid_time] <- as.POSIXct(paste(clean_data$date[valid_time],
        sprintf("%02d:00:00", clean_data$hour[valid_time])),format = "%Y-%m-%d %H:%M:%S",tz = "Asia/Shanghai")


#---------- CHECK NEGATIVE MEASUREMENTS --------#

pollutants <- c("PM2.5", "PM10", "SO2", "NO2", "CO", "O3")

negative_pollutants <- sapply(clean_data[pollutants],function(x) sum(x < 0, na.rm = TRUE))

cat("Negative pollutant values:")
print(negative_pollutants)


# Replace negative pollutant values with NA
for (variable in pollutants) {clean_data[[variable]][clean_data[[variable]] < 0] <- NA}


# Check and replace negative wind speeds
negative_wspm_before <- sum(clean_data$WSPM < 0, na.rm = TRUE)

clean_data$WSPM[clean_data$WSPM < 0] <- NA_real_

cat("Negative wind speeds before cleaning:", negative_wspm_before)
# Negative temperature and dew point values are allowed.
# Zero rainfall and zero wind speed are also valid.


#---------- CHECK REPEATED STATION AND TIME RECORDS --------#

key_text <- paste(clean_data$station, clean_data$year,
                  clean_data$month, clean_data$day,
                  clean_data$hour, sep = "|")

key_counts <- table(key_text)

repeated_keys <- names(key_counts[key_counts > 1])

duplicate_key_review <- clean_data[key_text %in% repeated_keys, ]


# Check repeated records with valid timestamps
valid_key_text <- paste(clean_data$station,
                        clean_data$datetime, sep = "|")

valid_key_text[is.na(clean_data$datetime)] <- NA_character_

valid_duplicate_rows <- clean_data[
  !is.na(valid_key_text) &
    (duplicated(valid_key_text) |
       duplicated(valid_key_text, fromLast = TRUE)),]


# Records with invalid hours
invalid_hour_review <- clean_data[clean_data$invalid_hour, ]


#------------ INVALID TEMPERATURE RECORDS ----------------#

# Replace negative wind speed values with NA
clean_data$WSPM[!is.na(clean_data$WSPM) & clean_data$WSPM < 0] <- NA

# Verify that no negative wind speed values remain
sum(clean_data$WSPM < 0, na.rm = TRUE)

# Check updated missing wind speed values
sum(is.na(clean_data$WSPM))


#------------ MISSING VALUE AND STATION SUMMARIES --------#

missing_summary <- data.frame(variable = names(clean_data),
  missing_n = sapply(clean_data, function(x) sum(is.na(x))),
  stringsAsFactors = FALSE)

missing_summary$missing_percent <- round(100 * missing_summary$missing_n / nrow(clean_data), 2)


# PM2.5 summary by station
station_summary <- clean_data %>% group_by(station) %>%
  summarise(records = n(),PM25_missing = sum(is.na(`PM2.5`)),
    PM25_mean = mean(`PM2.5`, na.rm = TRUE),
    PM25_median = median(`PM2.5`, na.rm = TRUE),
    .groups = "drop")

cat("--- Missing Values After Preparation ---")
print(missing_summary)

cat("--- PM2.5 Summary by Station ---")
print(station_summary)


#------------ PREPARE DATA FOR ANALYSIS --------#

analysis_data <- clean_data

# PM2.5 is the target variable.
# The following variables will be used as predictors.
predictors <- c("PM10", "SO2", "NO2", "CO", "O3", "TEMP",
                "PRES", "DEWP", "RAIN", "WSPM", "wd", "station")

model_columns <- c("PM2.5", "datetime", predictors)


# Create a separate dataset without missing values
# in the selected modelling columns.

model_data <- analysis_data[
  complete.cases(analysis_data[, model_columns]),]


# Display final row counts

cat("--- Final Row Counts ---")

cat("Cleaned dataset:", nrow(clean_data), "rows")

cat("Analysis dataset:", nrow(analysis_data), "rows")

cat("Modelling dataset:", nrow(model_data), "rows")

cat("Rows not used in the baseline model:",
    nrow(clean_data) - nrow(model_data))


# Verify that no -999 values remain
sum(clean_data$TEMP == -999, na.rm = TRUE)

# Check updated missing temperature values
sum(is.na(clean_data$TEMP))


#-------------- FINAL VALIDATION ----------------#

cat("--- Final Validation ---")

cat("Exact duplicate rows left:",
    sum(duplicated(clean_data)))

cat("Invalid calendar dates:",
    sum(clean_data$invalid_date))

cat("Invalid-hour records:",
    sum(clean_data$invalid_hour))

cat("Negative wind speeds left:",
    sum(clean_data$WSPM < 0, na.rm = TRUE))

cat("Repeated station/date/hour groups:",
    length(repeated_keys))

cat("Repeated rows for review:",
    nrow(duplicate_key_review))

cat("Repeated valid-timestamp rows:",
    nrow(valid_duplicate_rows))

cat("Unexpected station labels:",
    paste(setdiff(unique(clean_data$station), stations_expected),
          collapse = ", "))


# Check expected row counts

if (nrow(clean_data) != 175320) {
  warning("Cleaned row count differs from the expected 175,320.")
}

if (nrow(model_data) != 156006) {
  warning("Modelling row count differs from the expected 156,006.")
}


#------------------ CREATE GRAPHS -------------------#


# 1. PM2.5 Distribution (Histogram)

hist(clean_data$`PM2.5`,
     main = "PM2.5 Distribution",
     xlab = "PM2.5 Concentration",
     ylab = "Frequency",
     col = "lightblue")


# 2. PM2.5 Levels by Station (Boxplot)

boxplot(`PM2.5` ~ station,
        data = clean_data,
        main = "PM2.5 Levels by Station",
        xlab = "Station",
        ylab = "PM2.5 Concentration",
        col = "lightgreen")


# 3. Average PM2.5 by Month (Bar Chart)

monthly_pm25 <- aggregate(`PM2.5` ~ month,
                          data = clean_data,
                          FUN = mean,
                          na.rm = TRUE)

barplot(monthly_pm25$`PM2.5`,
        names.arg = monthly_pm25$month,
        main = "Average PM2.5 by Month",
        xlab = "Month",
        ylab = "Average PM2.5 Concentration",
        col = "lightblue")


