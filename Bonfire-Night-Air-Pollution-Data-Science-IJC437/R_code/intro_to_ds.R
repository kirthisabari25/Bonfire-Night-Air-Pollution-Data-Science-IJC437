#-----------------------------------Libraries-----------------------------------
library(tidyverse)
library(lubridate)
#-----------------------------------load data-----------------------------------
data<-read_csv("intro_ds_clean.csv",show_col_types=FALSE)%>%
  mutate(date = dmy(date),        
  year = year(date))
#-------------------------------------------------------------------------------
data_long<-data %>%pivot_longer(
    cols=c(pm25,pm10,no2),
    names_to="pollutant",
    values_to="value")%>%mutate(
    pollutant=factor(pollutant,levels=c("pm25","pm10","no2"),
                     labels=c("PM2.5","PM10","NO2")))
#--------------------------------distribution-----------------------------------
# Colourblind friendly palette
colour<- c(
  "PM2.5"="#0072B2",  # Brilliant Blue
  "PM10"="#E69F00",  # Orange
  "NO2"="#009E73")  # Bluish Green
ggplot(data_long,aes(x=value,fill=pollutant))+
  geom_histogram(bins=30,colour="white")+
  facet_wrap(~pollutant,scales="free_x")+
  scale_fill_manual(values=colour)+
  labs(
    title="Distributions of PM2.5, PM10, and NO2 (All Cities, All Years)",
    x="Concentration (µg/m³)",
    y="Count",
    caption="Figure:1 Faceted histograms showing pollutant concentration distributions across all observations.")+
  theme_minimal()+theme(legend.position = "none",
                        plot.caption = element_text(hjust = 0.5))
#-----------------------------numerical summaries-------------------------------
data_long %>%group_by(pollutant)%>%summarise(
  mean=mean(value,na.rm =TRUE),
    median=median(value,na.rm=TRUE),
    p95=quantile(value,0.95,na.rm=TRUE),
    max=max(value,na.rm=TRUE),
    .groups="drop")
#--------------------------------RQ2--------------------------------------------
data <- data %>%mutate(
    bonfire_day=as.numeric(date-as.Date(paste0(year,"-11-01"))),
    period=case_when(
      bonfire_day<4~"Baseline",
      bonfire_day==4~"Bonfire",
      bonfire_day>4~"Recovery"),
    period=factor(period,levels=c("Baseline","Bonfire","Recovery")))
#-------------------------------box plot----------------------------------------
# City colour palette
colour2 <- c(
  "Leeds"="#E69F00",  # Hot Butter
  "Manchester"="#56B4E9",  # Sky Blue
  "Nottingham"="#009E73",  # Bluish-green
  "Sheffield"="#F0E442",  # Warm yellow
  "York"="#0072B2")   # Brilliant Blue
ggplot(data,aes(x=period,y=pm25,fill=city)) +
  geom_boxplot(alpha=0.8,outlier.alpha =0.4) +
  scale_fill_manual(values=colour2) +
  labs(
    title="PM2.5 by Period and City",
    x = "",
    y = "PM2.5 (µg/m³)",
    fill = "City",
    caption = "Figure:2 Distribution of hourly PM2.5 concentrations by period and city, showing pronounced increases on Bonfire Night.")+
  theme_minimal()+theme(plot.caption=element_text(hjust=0.5))
#-------------------------------------------------------------------------------
rq2_summary<-data %>%group_by(city, period) %>%summarise(
    mean_pm25=mean(pm25,na.rm=TRUE),
    median_pm25=median(pm25,na.rm=TRUE),
    p95_pm25=quantile(pm25,0.95,na.rm=TRUE),
    .groups="drop")
rq2_summary
#---------------------------------RQ3-------------------------------------------
ggplot(data,aes(x=wind_factor,y=pm25))+
  geom_point(alpha=0.3,colour="#0072B2")+
  geom_smooth(method="lm",se =FALSE,colour = "#D55E00")+
  labs(
    title="PM2.5 vs wind factor",
    x="Wind factor",
    y="PM2.5 (µg/m³)",
    caption="Figure:3 PM2.5 concentrations plotted against wind factor.") +
  theme_minimal()+theme(plot.caption = element_text(hjust = 0.5))
mod_wind<-lm(pm25~wind_factor,data=data)
summary(mod_wind)
plot(mod_wind,which = 1)
mod_multi <- lm(pm25 ~ wind_factor + period, data = data)
summary(mod_multi)
#------------------------------------RQ4----------------------------------------
data <- data %>%mutate(covid_period=if_else(year %in% c(2020,2021),"COVID years","Non-COVID years"),
    covid_period=factor(covid_period,levels=c("Non-COVID years","COVID years")))
#-------------------------------------------------------------------------------
rq4_summary<-data %>%group_by(city,period,covid_period) %>%summarise(
    mean_pm25=mean(pm25,na.rm=TRUE),
    .groups="drop")
rq4_summary
#-------------------------------------------------------------------------------
# COVID vs non-COVID colour palette
covid_colours<-c("COVID years"="#E66100",  # Orange
  "Non-COVID years"="#5D3A9B")  # Purple
ggplot(rq4_summary,aes(x=period,y=mean_pm25,group=covid_period,colour=covid_period)) +
  geom_line(linewidth=1)+
  geom_point(size=2)+
  facet_wrap(~city)+
  scale_colour_manual(values=covid_colours)+
  labs(
    title="Mean PM2.5 by Period in COVID vs Non-COVID Years, by City",
    x="Period",
    y="Mean PM2.5 (µg/m³)",
    colour="Year type",
    caption="Figure:4 Mean PM2.5 concentrations by period for COVID and non-COVID years across cities.")+
  theme_minimal()+theme(plot.caption = element_text(hjust = 0.5))
mod_covid<-lm(pm25~period+covid_period,data=data)
summary(mod_covid)

#---------------------------------------RQ5-------------------------------------
agg<-data %>%group_by(city,year,period,covid_period)%>%summarise(
    mean_pm25=mean(pm25,na.rm=TRUE),
    mean_pm10=mean(pm10,na.rm=TRUE),
    mean_no2= mean(no2,na.rm=TRUE),
    mean_wind=mean(wind_factor,na.rm=TRUE),
    .groups="drop")
pca<-prcomp(agg%>%select(mean_pm25,mean_pm10,mean_no2,mean_wind),scale.=TRUE)
summary(pca)
#-------------------------------------------------------------------------------
# COVID vs non-COVID colour palette
pca_colours<-c("Non-COVID years"="#FFC20A",  # Yellow
  "COVID years"= "#DC3220" )  # Red
agg_pca<-agg %>%mutate(PC1=pca$x[, 1],PC2=pca$x[, 2])
ggplot(agg_pca,aes(x=PC1,y=PC2,colour=covid_period))+
  geom_point(size=2.5,alpha=0.7)+
  facet_wrap(~period)+
  scale_colour_manual(values=pca_colours)+
  labs(
    title="PCA of Pollution and Wind (City–Year–Period Means)",
    x="PC1",
    y="PC2",
    colour="Year type",
    caption="Figure:5 PCA scores of aggregated pollution and wind variables by period, coloured by COVID and non-COVID years.")+
  theme_minimal()+theme(plot.caption = element_text(hjust = 0.5))



