# ---------------------------- Trend analysis 2017–2024-------------------------
#-------------------------------------libraries---------------------------------
library(tidyverse)
library(lubridate)
library(broom)

#---------------------------Load your cleaned dataset---------------------------
df<-read_csv("intro_ds_clean.csv",show_col_types=FALSE) %>%mutate(date=dmy(date),                 
                                                                  year=year(date))%>%filter(year>=2017,year<=2024)
#---------------------------Choose pollutants to analyse------------------------
pollutant<-c("pm25","pm10","no2")
#-------------------------Annual means (overall + by city)----------------------
annual_city<-df %>%
  pivot_longer(all_of(pollutants),names_to="pollutant",values_to="value")%>%
  filter(!is.na(value)) %>%group_by(city,year,pollutant) %>%
  summarise(mean_value=mean(value,na.rm=TRUE),.groups="drop")
annual_overall<- df %>%pivot_longer(all_of(pollutants), 
                                    names_to ="pollutant",values_to ="value")%>%filter(!is.na(value)) %>%
  group_by(year, pollutant) %>%summarise(mean_value=mean(value,na.rm=TRUE),.groups="drop")%>%
  mutate(city="ALL_CITIES")

#------------------------------------Combine------------------------------------
annual_all<-bind_rows(annual_overall,annual_city)

#----------------Trend test (linear regression): mean_value ~ year--------------
trend_tbl<-annual_all%>%group_by(city,pollutant)%>%nest()%>%
  mutate(model=map(data,~lm(mean_value~year,data =.x)),
         tidied=map(model,~tidy(.x)),
         glanced=map(model,~ glance(.x)))%>%
  unnest(tidied)%>%filter(term=="year")%>%
  select(city,pollutant,slope=estimate,p_value=p.value) %>%
  mutate(direction=case_when(p_value<0.05&slope>0~"INCREASING (significant)",
                             p_value<0.05&slope<0~"DECREASING (significant)",TRUE~"NO CLEAR TREND (not significant)"))%>%
  arrange(pollutant,city)
print(trend_tbl)

#---------------------------Plot annual mean trends-----------------------------
p_trend<-ggplot(annual_all,aes(x=year,y=mean_value))+geom_line()+geom_point()+
  facet_grid(pollutant~city,scales="free_y")+
  labs(title="Annual mean pollution trends (2017–2024)",
       x="Year",
       y="Annual mean concentration")+theme_minimal()
#---------------------------------------end-------------------------------------