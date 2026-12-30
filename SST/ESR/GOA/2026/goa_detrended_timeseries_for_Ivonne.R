#2024 figures for GOA ESR
# originally written in 2021
library(tidyverse)
library(heatwaveR)
library(lubridate)
library(viridis)
library(cowplot)
library(ggplottimeseries)
library(odbc)
library(getPass)
library(zoo)


#  Load 508 compliant NOAA colors
OceansBlue1='#0093D0'
OceansBlue2='#0055A4' # rebecca dark blue
CoralRed1='#FF4438'
Crustacean1='#FF8300'
SeagrassGreen1='#93D500'
SeagrassGreen4='#D0D0D0' # This is just grey
UrchinPurple1='#7F7FFF'
WavesTeal1='#1ECAD3'

mytheme <- theme(strip.text = element_text(size=10,color="white",family="sans",face="bold"),
                 strip.background = element_rect(fill=OceansBlue2),
                 axis.title = element_text(size=10,family="sans",color="black"),
                 axis.text = element_text(size=10,family="sans",color="black"),
                 panel.border=element_rect(colour="black",fill=NA,size=0.5),
                 panel.background = element_blank(),
                 plot.margin=unit(c(0.65,0,0.65,0),"cm"),
                 legend.position=c(0.6,0.7),
                 legend.background = element_blank(),
                 legend.key.size = unit(1,"line"))

#  Make a function to combine calls to ts2clm() and detect_event()  
# mhwfun <- function(region){
#   detect_event(ts2clm(data %>% filter(Ecosystem_sub==region), climatologyPeriod = c("1986-01-01", "2015-12-31")))
# }

newdat <- httr::content(httr::GET('https://apex.psmfc.org/akfin/data_marts/akmp/ecosystem_sub_crw_avg_sst?ecosystem_sub=Eastern%20Gulf%20of%20Alaska,Western%20Gulf%20of%20Alaska&start_date=19850101&end_date=20261228'), type = "application/json") %>% 
  bind_rows %>% 
  mutate(date=as_date(READ_DATE)) %>% 
  data.frame %>% 
  dplyr::select(date,meansst=MEANSST,Ecosystem_sub=ECOSYSTEM_SUB) %>% 
  mutate(doy=yday(date),
         year=year(date),
         month=month(date),
         day=day(date),
         newdate=as.Date(ifelse(month>=12,as.character(as.Date(paste("1999",month,day,sep="-"),format="%Y-%m-%d")),
                                as.character(as.Date(paste("2000",month,day,sep="-"),format="%Y-%m-%d"))),format("%Y-%m-%d")),
         year2=ifelse(month>=12,year+1,year),
         Ecosystem_sub=factor(Ecosystem_sub,c("Western Gulf of Alaska", "Eastern Gulf of Alaska"))) %>% 
  arrange(date) 

#--------------------------------------------------------------------------------------------------------------------------
#  Figure 1. Seasonal sea surface temperatures (SST) for Gulf of Alaska ecosystem regions. 
#  Lines illustrate the 2020 SST (orange), 2019 SST (blue), 30-year mean SST (black), 
#  and each of the 1985-2018 SST (gray) time series
#--------------------------------------------------------------------------------------------------------------------------

#  Assign colors to different time series.
current.year.color <- "black"
last.year.color <- OceansBlue1
mean.color <- UrchinPurple1

#  Set default plot theme
theme_set(theme_cowplot())

#  Specify legend position coordinates
mylegx <- 0.625
mylegy <- 0.865

current.year <- max(newdat$year)
last.year <- current.year-1
climatology_start_year <- 1991
climatology_start_date <- "1991-01-01"
climatology_end_year <- 2020
climatology_end_date <- "2020-12-31"
mean.years <- climatology_start_year:climatology_end_year 
mean.lab <- paste0("Mean ",climatology_start_year,"-",climatology_end_year)


#devtools::install_github("brisneve/ggplottimeseries")


#  The following could all be combined but I have left it separated out to be more transparent.
df1 <- newdat %>% 
  filter(Ecosystem_sub=="Western Gulf of Alaska")

#  Perform the time series decomposition for the EGOA, setting the frequency as 365.25 because we have daily data with leap years.
#dts1 is a function from the ggplottimeseries package and is a wrapper for the decompose function from 
df1 <- dts1(df1$date,df1$meansst,365.25, type = "additive") %>% 
  mutate(Ecosystem_sub="Western Gulf of Alaska",
         year=year(date))

#  Repeat for the wgoa
df2 <- newdat %>% 
  filter(Ecosystem_sub=="Eastern Gulf of Alaska")

df2 <- dts1(df2$date,df2$meansst,365.25, type = "additive") %>% 
  mutate(Ecosystem_sub="Eastern Gulf of Alaska",
         year=year(date))

#  Combine the time series decompositions for each area and reorder the factors.
df <- df1 %>% 
  bind_rows(df2)%>%
  mutate(Ecosystem_sub=factor(Ecosystem_sub,c("Western Gulf of Alaska", "Eastern Gulf of Alaska")))

#  Create the horizontal mean and sd lines for the 30 year baseline period.
dfmean <- df %>% 
  group_by(Ecosystem_sub) %>% 
  summarise(meantrend=mean(trend[between(year,climatology_start_year,climatology_end_year)],na.rm=TRUE),
            sdtrend=sd(trend[between(year,climatology_start_year,climatology_end_year)],na.rm=TRUE)) 


png(paste0("GOA/",current.year,"/GOA_detrended_timeseries_for_Ivonne.png"),width=7,height=5,units="in",res=300)
df %>% 
  ggplot(aes(x = date, y = trend)) + 
  geom_line() + 
  geom_hline(data=dfmean,aes(yintercept=meantrend),linetype=2) +
  geom_hline(data=dfmean,aes(yintercept=meantrend+sdtrend),linetype=2,color="red") +
  geom_hline(data=dfmean,aes(yintercept=meantrend-sdtrend),linetype=2,color="red") +
  facet_wrap(~Ecosystem_sub) + 
  theme_bw()+
  theme(strip.text = element_text(size=10,color="white",family="sans",face="bold"),
        strip.background = element_rect(fill=OceansBlue2),
        axis.title = element_text(size=10,family="sans"),
        axis.text = element_text(size=10,family="sans"),
        panel.border=element_rect(colour="black",size=0.5, fill=NA),
        plot.margin=unit(c(0.65,0,0.65,0),"cm")) + 
  ylab("Sea surface temperature (C)") + 
  xlab("Date")
dev.off()

