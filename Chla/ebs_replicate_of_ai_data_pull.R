library(tidyverse)
library(lubridate)
library(forcats)
library(readxl)
library(viridis)
library(magrittr)
library(ggridges)
library(RJDBC)
library(getPass)
library(cowplot)
library(keyring)

# pull data from akfin
#connect to akfin
# connect to AKFIN
options(java.parameters="-Xmx8g")

jdbcDriver <- JDBC(driverClass="oracle.jdbc.OracleDriver", classPath="../../snippets/dbconnect/java/ojdbc8.jar")

con_j <- dbConnect(jdbcDriver, 
                   #"jdbc:oracle:thin:@//tiger:2045/akfin.psmfc.org", 
                   "jdbc:oracle:thin:@akfin",
                   key_list("akfin_oracle_db")$username, 
                   keyring::key_get("akfin_oracle_db", keyring::key_list("akfin_oracle_db")$username))

### download data for Noel ###
start<-Sys.time()
data<-dbFetch(dbSendQuery(con_j, "select round(chlorophyll,2) chla, 
                          to_date(read_date,'YYYY-MM-DD')+4 mid_date, 
                          latitude,
                          longitude,
                          ecosystem_subarea, 
                          depth,
                          waters_cod state_fed,
                          stat_area
from env_data.occci_chla a
left join env_data.occci_spatial_lookup b on a.occci_id=b.occci_id
where extract(month from to_date(read_date,'YYYY-MM-DD')+4) in (4, 5, 6, 8, 9, 10)
and depth between -200 and -10
and ecosystem_area = ('Eastern Bering Sea')"))%>%
  rename_with(tolower) %>%
  mutate(year=year(mid_date))
end<-Sys.time()
end-start

# data broken into spring and fall
fall <- data %>%
  mutate(month=month(mid_date)) %>%
  filter(month>7)
write.csv(fall, "data/ebs_fall_occci_2026.csv", row.names=FALSE)

spring <- data %>%
  mutate(month=month(mid_date)) %>%
  filter(month<=7)
write.csv(spring, "data/ebs_spring_occci_2026.csv", row.names=FALSE)