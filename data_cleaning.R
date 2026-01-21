# ----------------------Data cleaning and preparation---------------------------
#-------------------------------------libraries---------------------------------
library(tidyverse)
library(lubridate)
library(hms)
# Load raw data 
raw <- read_csv("intro_ds.csv", show_col_types = FALSE)

# ---------------Reshape to long format and remove missing values---------------
long_clean<-raw %>%pivot_longer(cols=c(pm25,pm10,no2),
    names_to="pollutant",
    values_to="value")%>%filter(!is.na(value))

# ------------------------------Convert back to wide format----------------------
wide_clean<-long_clean %>%pivot_wider(id_cols=c(city,year,date,time),
    names_from=pollutant,values_from=value)

# ---------------------- Create unified datetime variable-----------------------
wide_clean<-wide_clean %>%mutate(date=dmy(date),
    time=as_hms(time),datetime=as.POSIXct(paste(date,format(time,"%H:%M:%S")),tz = "UTC"))

# -------------------------Aggregate meteorological indicator-------------------
wind_tbl<-raw %>%mutate(date=dmy(date),
    time=as_hms(time))%>%
  group_by(city,year,date,time) %>%summarise(
    wind_factor=mean(wind_factor,na.rm=TRUE),
    .groups = "drop")

# ---------------------Merge pollution and meteorology data---------------------
final_data<- wide_clean%>%left_join(wind_tbl,by=c("city","year","date","time")) %>%
  arrange(city,datetime)

# -------------------------Basic data validation checks-------------------------
# Check for duplicated timestamps within cities
any(duplicated(final_data[,c("city","datetime")]))
# Proportion of complete pollutant observations
mean(complete.cases(final_data[,c("pm25","pm10","no2")]))
# Final dataset structure
glimpse(final_data)

# -----------------------------Save cleaned dataset-----------------------------


write_csv(final_data, "intro_ds_clean.csv")
