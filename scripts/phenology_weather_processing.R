# ---------------------------------
# 0. Set up some general file paths
# ---------------------------------
library(ggplot2)
library(gghighlight)
library(dplyr)

path.google <- "~/Google Drive/My Drive" # Mac

path.dat <- file.path(path.google,"/LivingCollections_Phenology/Data_Observations")
path.figs <- "~/Google Drive/My Drive/LivingCollections_Phenology/Reports/2026_02_End_Of_Year_Report/figures_2026_end"
if(!dir.exists("../data")) dir.create("../data/")
if(!dir.exists("../figures/")) dir.create("../figures/")


dir.met <- "../data_raw/meteorology"
dir.create(dir.met, recursive=T, showWarnings = F)
# ---------------------------------


# ---------------------------------
# 1. NOAA COOP Station data
# Use FedData Package to download station data and put it here
# ---------------------------------
ID="USC00115097"
vars.want <- c("TMAX", "TMIN", "PRCP", "SNOW", "SNWD")
path.ghcn=c("../data_raw/meteorology/GHCN_extracted/")
dir.raw="../data_raw/meteorology/GHCN_raw/"

source("phenology weather/met_download_GHCN.R"); 
source("phenology weather/met_gapfill.R")

download.ghcn(ID=ID, vars.in=vars.want, path.save=path.ghcn, dir.raw=dir.raw, gapfill=T, method="https")
# -------------------------------------


# -------------------------------------
# Calculating some cumulative statistics
# -------------------------------------
# Create a function to calculate values we're interested in for prediction
calc.indices <- function(dat){
  # Assumes upper case column names of: TMAX, TMIN, PRCP, YDAY
  # For chilling days, only start after the solstice (June 20th)
  dat$TMEAN <- apply(dat[,c("TMAX", "TMIN")], 1, mean)
  dat$GDD0 <- ifelse(dat$TMEAN>0, dat$TMEAN-0, 0)
  dat$GDD5 <- ifelse(dat$TMEAN>5, dat$TMEAN-5, 0)
  dat$CDD0 <- ifelse(dat$YDAY>172 & dat$TMEAN<0, 0-dat$TMEAN, 0)
  dat$CDD2 <- ifelse(dat$YDAY>172 & dat$TMEAN< -2, -2-dat$TMEAN, 0)
  dat$DaysNoRain <- NA
  
  dat[, c("GDD0.cum", "GDD5.cum", "CDD0.cum", "CDD2.cum", "PRCP.cum")] <- cumsum(dat[, c("GDD0", "GDD5", "CDD0", "CDD2", "PRCP")])
  
  dat[, c("NORAIN.cum")] <- cumsum(ifelse(dat[,"PRCP"]>0, 1, 0))
  
  # Calculating days since rain just in case
  dat$DaysNoRain[1] <- ifelse(dat$PRCP[1]>0, 0, 1)
  for(i in 2:nrow(dat)){
    dat$DaysNoRain[i] <- ifelse(dat$PRCP[i]>0, dat$DaysNoRain[i-1]+1, 0)
  }
  return(dat)
}

# For the "historical" GHCN data blorp
dat.ghcn <- read.csv(file.path(path.ghcn, "USC00115097_latest.csv"))
dat.ghcn$DATE <- as.Date(dat.ghcn$DATE)
summary(dat.ghcn)

yr.min <- 2007
yr.max <- lubridate::year(Sys.Date())
dat.ghcn2 <- data.frame()
for(YR in yr.min:yr.max){
  rows.yr <- which(dat.ghcn$YEAR==YR)
  # dat.yr <- dat.ghcn[rows.yr,]
  dat.tmp <- calc.indices(dat=dat.ghcn[rows.yr,])
  dat.ghcn2 <- rbind(dat.ghcn2, dat.tmp)
}
summary(dat.ghcn2)
head(dat.ghcn2)
#addding this in because I'm doing 2023 right now 
dat.ghcn2 <- dat.ghcn2[dat.ghcn2$YEAR>=2008,]
#dat.ghcn2 <- dat.ghcn2[dat.ghcn2$YEAR<2024,]

summary(dat.ghcn2)
head(dat.ghcn2)
#creating a data frame of just the last 5 years of weather data
dat.ghcn3 <- dat.ghcn2[dat.ghcn2$YEAR<=2026,]
summary(dat.ghcn3)
head(dat.ghcn3)
#making sure the date being shown only shows spring dates
dat.ghcn33 <- dat.ghcn3[dat.ghcn3$YDAY<=365,]
summary(dat.ghcn33)
head(dat.ghcn33)

#Subsetting out uncecessary columns for the phenology report
dat.ghcn4 <- dat.ghcn33[ ,c("YEAR","MONTH", "TMAX", "TMIN","PRCP", "DATE", "YDAY", "TMEAN", "PRCP.cum", "GDD5.cum","GDD0.cum")]
summary(dat.ghcn4)
head(dat.ghcn4)

#Just getting daily percipitation
dat.ghcn5 <- dat.ghcn4[ ,c("YEAR", "MONTH", "DATE", "YDAY", "PRCP.cum")]
summary(dat.ghcn5)

#calculating the mean daily percipation across years
dat.ghcn5mean <- aggregate(PRCP.cum ~ YDAY,dat=dat.ghcn5, FUN=mean, NA.rm=T)

#attemtption to generte a graph
png(file.path(path.figs,"2026_Cumulative_Precipitation.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn5) +
  geom_line(aes(x=YDAY, y=PRCP.cum, color=as.factor(YEAR)))+
  geom_smooth(data=dat.ghcn5mean)+ (aes(x=YDAY, y=PRCP.cum))+
  # scale_color_manual(name="Year") +
  # scale_fill_manual(name="Year") +
  labs(title="Cumulative Precipitation", y="Precipitation in cm", x="Day of Year", color="Year") +
  scale_x_continuous(breaks = seq(0, 365, by = 25)) +  # Set breaks every 25 days
  theme_classic()
dev.off()

#using a smooth point graph I don't know if this is relevant
ggplot(data=dat.ghcn5) +
  geom_smooth(aes(x=YDAY, y=PRCP.cum, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  labs(title="Cumulative Precipitation", y="Precipitation in cm", x="Day of Year", color="Year", fill="Year")

#doing the same thing as lines 73-83 above but for TMEAN
dat.ghcn6 <- dat.ghcn4[ ,c("YEAR", "MONTH", "DATE", "YDAY", "TMEAN")]
summary(dat.ghcn6)

dat.ghcn6mean <- aggregate(TMEAN ~ YDAY,dat=dat.ghcn6, FUN=mean, NA.rm=T)

#(color = "green", linetype = "dashed", aes(x=YDAY, Y=TMEAN))+
#graph of Mean Temperature

png(file.path(path.figs,"Average Daily Temperature.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn6) +
  geom_line(aes(x=YDAY, y=TMEAN, color=as.factor(YEAR)))+
 #geom_smooth(aes (x=YDAY, y=TMEAN))+
  gghighlight::gghighlight(YEAR== "2026") +
   geom_smooth(data= dat.ghcn6mean, color = "black", linetype = "dashed", aes(x=YDAY, y=TMEAN))+
  labs(title="Average Daily Temperature", y="Temperature deg. C", x="Day of Year", color="Year") +
  scale_x_continuous(breaks = seq(0, 60, by = 5)) +
  scale_y_continuous(breaks = seq(-30, 10, by = 5)) +
  theme_classic()
dev.off() 


#using a smooth point graph I don't know if this is relevant
ggplot(data=dat.ghcn6) +
  geom_smooth(aes(x=YDAY, y=TMEAN, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  labs(title="Average Daily Temperature", y="Temperature ?C", x="Day of Year", fill="Year", color="Year")

#Just getting GDD5
dat.ghcn7 <- dat.ghcn4[ ,c("YEAR", "MONTH", "DATE", "YDAY", "GDD5.cum")]
summary(dat.ghcn7)

dat.ghcn7 <- dat.ghcn7 [dat.ghcn7$YDAY<=59,]
summary(dat.ghcn7)

#attemtption to generte a graph
#png(file.path(path.figs,"Cumulative GDD5.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn7) +
  geom_line(aes(x=YDAY, y=GDD5.cum, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  gghighlight::gghighlight(YEAR== "2026") +
  labs(title="Cumulative Growing Degree Days", y="Cumulative GDD5", x="Day of Year", color="Year") +
  theme_classic()
dev.off()

#using a smooth point graph I don't know if this is relevant
ggplot(data=dat.ghcn7) +
  geom_smooth(aes(x=YDAY, y=GDD5.cum, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  labs(title="Cumulative Growing Degree Days", y="Cumulative GDD5", x="Day of Year", fill="Year", color="Year")
###
##GDD0##
#Just getting GDD5
dat.ghcn8 <- dat.ghcn4[ ,c("YEAR", "MONTH", "DATE", "YDAY", "GDD0.cum")]
summary(dat.ghcn8)

dat.ghcn8 <- dat.ghcn8 [dat.ghcn8$YDAY<=59,]
summary(dat.ghcn8)

#attemtption to generte a graph
png(file.path(path.figs,"Cumulative GDD5.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn8) +
  geom_line(aes(x=YDAY, y=GDD0.cum, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  gghighlight::gghighlight(YEAR== "2026") +
  labs(title="Cumulative Growing Degree Days", y="Cumulative GDD", x="Day of Year", color="Year") +
  theme_classic()
dev.off()

#using a smooth point graph I don't know if this is relevant
ggplot(data=dat.ghcn7) +
  geom_smooth(aes(x=YDAY, y=GDD5.cum, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  labs(title="Cumulative Growing Degree Days", y="?", x="Day of Year", fill="Year", color="Year")



#----################# Graphing for everything since 200#################
dat.ghcn13 <- dat.ghcn2[dat.ghcn2$YEAR>=2008,]
summary(dat.ghcn13)
head(dat.ghcn13)

#Subsetting out uncecessary columns for the phenology report
dat.ghcn14 <- dat.ghcn13[ ,c("YEAR","MONTH", "TMAX", "TMIN","PRCP", "DATE", "YDAY", "TMEAN", "PRCP.cum", "GDD5.cum")]
summary(dat.ghcn14)
head(dat.ghcn14)

#Just getting daily percipitation
dat.ghcn15 <- dat.ghcn14[ ,c("YEAR", "MONTH", "DATE", "YDAY", "PRCP.cum")]
summary(dat.ghcn15)

#calculating the mean daily percipation across years
dat.ghcn15mean <- aggregate(PRCP.cum ~ YDAY,data=dat.ghcn15, FUN=mean, NA.rm=T)

#attemtption to generte a graph
#png(file.path(path.figs,"Cumulative Precipitation Since 2007.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn15) +
  geom_line(aes(x=YDAY, y=PRCP.cum, color=as.factor(YEAR)))+
  gghighlight::gghighlight(YEAR== "2026")     +
  geom_smooth(data=dat.ghcn15mean)+ (aes(x=YDAY, y=PRCP.cum))+
  # scale_color_manual(name="Year") +
  # scale_fill_manual(name="Year") +
  labs(title="Cumulative Precipitation", y="Precipitation in cm", x="Day of Year", color="Year") +
  scale_x_continuous(breaks = seq(0, 365, by = 25)) +
  theme_classic()
dev.off()
#graphing only drought years
# Filter the data to include only the selected years
dat.drought <- dat.ghcn15 %>% filter(YEAR %in% c(2024, 2023, 2021, 2012))


ggplot(data=dat.drought) +
  geom_line(aes(x=YDAY, y=PRCP.cum, color=as.factor(YEAR)))+
  #gghighlight::gghighlight(YEAR== "2024")     +
  geom_smooth(data=dat.ghcn15mean)+ (aes(x=YDAY, y=PRCP.cum))+
  # scale_color_manual(name="Year") +
  # scale_fill_manual(name="Year") +
  labs(title="Cumulative Precipitation", y="Precipitation in cm", x="Day of Year", color="Year") +
  scale_x_continuous(breaks = seq(0, 365, by = 25)) +
  theme_classic()



#using a smooth point graph I don't know if this is relevant
ggplot(data=dat.ghcn15) +
  geom_smooth(aes(x=YDAY, y=PRCP.cum, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  labs(title="Cumulative Precipitation", y="Precipitation in cm", x="Day of Year", color="Year", fill="Year")

#doing the same thing as lines 73-83 above but for TMEAN
dat.ghcn16 <- dat.ghcn14[ ,c("YEAR", "MONTH", "DATE", "YDAY", "TMEAN")]
summary(dat.ghcn16)
dat.ghcn16mean <- aggregate(TMEAN ~ YDAY,dat=dat.ghcn16, FUN=mean, NA.rm=T)

#graph of Mean Temperature
png(file.path(path.figs,"Average Daily Temperature Since 2007.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn16) +
  geom_line(aes(x=YDAY, y=TMEAN, color=as.factor(YEAR)))+
  geom_smooth(aes (x=YDAY, y=TMEAN))+
  gghighlight::gghighlight(YEAR== "2026") +
  geom_smooth(data= dat.ghcn16mean, color = "black", linetype = "dashed", aes(x=YDAY, y=TMEAN))+
  labs(title="Average Daily Temperature", y="Temperature deg. C", x="Day of Year", color="Year") +
  scale_x_continuous(breaks = seq(0, 365, by = 25)) +  # Set breaks every 25 days
  theme_classic()
dev.off() 

#using a smooth point graph I don't know if this is relevant
ggplot(data=dat.ghcn16) +
  geom_smooth(aes(x=YDAY, y=TMEAN, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  labs(title="Average Daily Temperature", y="Temperature ?C", x="Day of Year", fill="Year", color="Year")

#Just getting GDD5
dat.ghcn17 <- dat.ghcn14[ ,c("YEAR", "MONTH", "DATE", "YDAY", "GDD5.cum")]
summary(dat.ghcn17)

dat.ghcn17 <- dat.ghcn17 [dat.ghcn17$YDAY<=180,]
summary(dat.ghcn17)

#attemtption to generte a graph
png(file.path(path.figs,"Cumulative GDD5 Since 2007.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn17) +
  geom_line(aes(x=YDAY, y=GDD5.cum, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  gghighlight::gghighlight(YEAR== "2026") +
  labs(title="Cumulative Growing Degree Days", y="Cumulative GDD5", x="Day of Year", color="Year") +
  theme_classic()
dev.off()

#using a smooth point graph I don't know if this is relevant
ggplot(data=dat.ghcn17) +
  geom_smooth(aes(x=YDAY, y=GDD5.cum, fill=as.factor(YEAR), color=as.factor(YEAR)))+
  labs(title="Cumulative Growing Degree Days", y="?", x="Day of Year", fill="Year", color="Year")

#Getting cumulative precipitation for just this year
dat.ghcn18 <- dat.ghcn2[dat.ghcn2$YEAR=="2026", c("YEAR", "MONTH", "DATE", "YDAY", "PRCP.cum")]
summary(dat.ghcn18)
#looking at cumulative precipitation only before December first since most trees will have gone dormant by then.
dat.ghcn18 <- dat.ghcn18 [dat.ghcn18$YDAY<=359,]
summary(dat.ghcn18)

#comparing it to the averages for all years without December and for all years before this year
dat.ghcn151 <- dat.ghcn14[ ,c("YEAR", "MONTH", "DATE", "YDAY", "PRCP.cum")]
summary(dat.ghcn151)
dat.ghcn151 <- dat.ghcn151 [dat.ghcn151$YDAY<=359,]
summary(dat.ghcn151)
dat.ghcn151 <- dat.ghcn151 [dat.ghcn151$YEAR<2026,]
summary(dat.ghcn151)

#writing a csv out need to change the data fram to what ever .ghcn I'm writing
#write.csv(dat.ghcn2, file.path(path.out, "data", "Weather_ArbCOOP_historical_latest.csv"), row.names=F)


#Just getting daily percipitation
dat.ghcnx <- dat.ghcn2[ ,c("YEAR", "MONTH", "DATE", "YDAY", "PRCP")]
summary(dat.ghcnx)


# png(file.path(path.figs,"Daily 2023 precipitation.png"), height=4, width=6, units="in", res=320)
# ggplot(data=dat.ghcnx) +
#   geom_line(aes(x=YDAY, y=PRCP, color=as.factor(YEAR)))+
#   geom_smooth(aes (x=YDAY, y=PRCP))+
#   gghighlight::gghighlight(YEAR== "2023") +
#   geom_smooth(data= dat.ghcnxmean, color = "black", linetype = "dashed", aes(x=YDAY, y=PRCP))+
#   labs(title="Precipitation", y="Precipitation in cm", x="Day of Year", color="Year") +
#   scale_x_continuous(breaks = seq(0, 365, by = 25)) +
#   theme_classic()
# dev.off() 


# Aggregate data by month to calculate total precipitation for each month in 2023
dat.ghcnp25 <- dat.ghcnx[dat.ghcnx$YEAR == 2026, ]
dat.ghcn25SUM <- aggregate(PRCP ~ MONTH , dat = dat.ghcnp25, FUN = sum, na.rm = TRUE)
dat.ghcnSUM <- aggregate(PRCP ~ MONTH + YEAR , dat = dat.ghcnx, FUN = sum, na.rm = TRUE)

#Filter the data to include only the selected years
dat.drought2 <- dat.ghcnx %>% filter(YEAR %in% c(2024, 2023, 2021, 2012))
# Calculate mean precipitation across all years for each month
dat.ghcnxmean <- aggregate(PRCP ~ MONTH, dat = dat.ghcnSUM, FUN = mean, na.rm = TRUE)

# Plotting monthly precipitation in 2023 with mean line
png(file.path(path.figs,"2023_monthly_precipitation.png"), height=4, width=6, units="in", res=320)
ggplot() +geom_bar(data = dat.ghcn25SUM, aes(x = factor(MONTH), y = PRCP, fill = "2026"), 
           stat = "identity", color = "black") +
  geom_line(data = dat.ghcnxmean, aes(x = MONTH, y = PRCP, linetype = "Mean monthly precipitation"), 
            color = "black") +
  scale_fill_manual(values = "lightblue4", name = NULL) +
  scale_linetype_manual(values = "dashed", name = NULL) +
  labs(title = "Monthly Precipitation 2026", 
       y = "Monthly Precipitation (mm)", 
       x = "Month") +
  scale_x_discrete(labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", 
                              "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
  theme_minimal() +
  theme(legend.position = "bottom")
dev.off()
#Filter the data to include only the selected years
dat.drought2 <- dat.ghcnx %>% filter(YEAR %in% c(2024, 2023, 2021, 2012))
dat.ghcnSUM <- aggregate(PRCP ~ MONTH + YEAR , dat = dat.drought2, FUN = sum, na.rm = TRUE)

# Calculate mean precipitation across all years for each month
dat.ghcnxmean <- aggregate(PRCP ~ MONTH, dat = dat.ghcnSUM, FUN = mean, na.rm = TRUE)

ggplot(data = dat.ghcn25SUM, aes(x = factor(MONTH), y = PRCP)) +
  geom_bar(stat = "identity", fill = "lightblue4", color = "black") +
  geom_line(data = dat.ghcnxmean, aes(x= MONTH, y = PRCP), color = "black", linetype = "dashed") +
  labs(title = "Monthly Precipitation 2023", y = "Monthly Precipitation (mm)", x = "Month") +
  scale_x_discrete(labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
  theme_minimal()
dev.off()

#getting everything through 2026
dat.ghcn19 <- dat.ghcn2[dat.ghcn2$YEAR<=2026, c("YEAR", "MONTH", "DATE", "YDAY", "TMAX", "TMIN", "TMEAN", "PRCP", "PRCP.cum", "GDD5.cum")]
summary(dat.ghcn19)
head(dat.ghcn19)

#leap years throw everything after Feb 28 off by a day, so shifting those days back one
#(Feb 29 just ends up on top of Feb 28)
dat.ghcn19$DOY <- ifelse(dat.ghcn19$YEAR %% 4 == 0 & dat.ghcn19$YDAY > 59, dat.ghcn19$YDAY - 1, dat.ghcn19$YDAY)

#first day of each month so the graphs can say Jan, Feb, Mar instead of day of year
month.start <- c(1, 32, 60, 91, 121, 152, 182, 213, 244, 274, 305, 335)


# -------------------------------------
# Water balance: rain minus how much water evaporates
# -------------------------------------
# Create a function to estimate how much water evaporates each day (Hargreaves method, mm/day)
# Only needs TMAX, TMIN, day of year and latitude
calc.pet <- function(TMAX, TMIN, YDAY, LAT){
  lat.rad <- LAT*pi/180
  dr <- 1 + 0.033*cos(2*pi*YDAY/365)         # distance from the sun
  dec <- 0.409*sin(2*pi*YDAY/365 - 1.39)     # angle of the sun
  ws <- acos(-tan(lat.rad)*tan(dec))         # sunset angle
  Ra <- (24*60/pi)*0.0820*dr*(ws*sin(lat.rad)*sin(dec) + cos(lat.rad)*cos(dec)*sin(ws)) # incoming sunlight
  PET <- 0.0023*0.408*Ra*((TMAX+TMIN)/2 + 17.8)*sqrt(pmax(TMAX-TMIN, 0))
  PET <- ifelse(PET<0, 0, PET)
  return(PET)
}

#41.81 is the latitude of the station
dat.ghcn19$PET <- calc.pet(TMAX=dat.ghcn19$TMAX, TMIN=dat.ghcn19$TMIN, YDAY=dat.ghcn19$YDAY, LAT=41.81)
dat.ghcn19$WATER <- dat.ghcn19$PRCP - dat.ghcn19$PET
summary(dat.ghcn19)


# -------------------------------------
# Calculating a few more things for each year
# -------------------------------------
dat.ghcn19$TMEAN7 <- NA       # 7 day average temperature
dat.ghcn19$WATER.cum <- NA    # cumulative rain minus evaporation
dat.ghcn19$DaysNoRain <- NA   # days in a row with less than 1 mm of rain
for(YR in unique(dat.ghcn19$YEAR)){
  rows.yr <- which(dat.ghcn19$YEAR==YR)
  #stats:: because dplyr also has a filter function
  dat.ghcn19$TMEAN7[rows.yr] <- as.numeric(stats::filter(dat.ghcn19$TMEAN[rows.yr], rep(1/7, 7), sides=2))
  dat.ghcn19$WATER.cum[rows.yr] <- cumsum(dat.ghcn19$WATER[rows.yr])
  
  dat.ghcn19$DaysNoRain[rows.yr[1]] <- ifelse(dat.ghcn19$PRCP[rows.yr[1]]<1, 1, 0)
  for(i in rows.yr[-1]){
    dat.ghcn19$DaysNoRain[i] <- ifelse(dat.ghcn19$PRCP[i]<1, dat.ghcn19$DaysNoRain[i-1]+1, 0)
  }
}
summary(dat.ghcn19)


# -------------------------------------
# 2026 compared to the normal range
# -------------------------------------
# Create a function to get the normal range for each day of the year
# MEDIAN = middle year, LOW25 to HIGH75 = middle half of years, LOW10 to HIGH90 = 8 out of 10 years
calc.normal <- function(dat, VAR){
  dat.norm <- aggregate(dat[,VAR], by=list(DOY=dat$DOY), FUN=median, na.rm=T)
  names(dat.norm) <- c("DOY", "MEDIAN")
  dat.norm$LOW10  <- aggregate(dat[,VAR], by=list(DOY=dat$DOY), FUN=quantile, probs=0.10, na.rm=T)$x
  dat.norm$LOW25  <- aggregate(dat[,VAR], by=list(DOY=dat$DOY), FUN=quantile, probs=0.25, na.rm=T)$x
  dat.norm$HIGH75 <- aggregate(dat[,VAR], by=list(DOY=dat$DOY), FUN=quantile, probs=0.75, na.rm=T)$x
  dat.norm$HIGH90 <- aggregate(dat[,VAR], by=list(DOY=dat$DOY), FUN=quantile, probs=0.90, na.rm=T)$x
  return(dat.norm)
}

#temperature
dat.ghcn20 <- calc.normal(dat=dat.ghcn19[dat.ghcn19$YEAR<2026,], VAR="TMEAN7")
summary(dat.ghcn20)

png(file.path(path.figs,"2026_Temperature_vs_Normal.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn20) +
  geom_ribbon(aes(x=DOY, ymin=LOW10, ymax=HIGH90), fill="grey85") +
  geom_ribbon(aes(x=DOY, ymin=LOW25, ymax=HIGH75), fill="grey65") +
  geom_line(aes(x=DOY, y=MEDIAN), linetype="dashed") +
  geom_line(data=dat.ghcn19[dat.ghcn19$YEAR==2026,], aes(x=DOY, y=TMEAN7), color="red3") +
  labs(title="Average Daily Temperature (7 day average)", subtitle="Red = 2026, dashed = 2008-2024 median, grey = normal range", y="Temperature deg. C", x="Month") +
  scale_x_continuous(breaks=month.start, labels=month.abb) +
  theme_classic()
dev.off()

#GDD5
dat.ghcn21 <- calc.normal(dat=dat.ghcn19[dat.ghcn19$YEAR<2026,], VAR="GDD5.cum")
summary(dat.ghcn21)

png(file.path(path.figs,"2026_GDD5_vs_Normal.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn21) +
  geom_ribbon(aes(x=DOY, ymin=LOW10, ymax=HIGH90), fill="grey85") +
  geom_ribbon(aes(x=DOY, ymin=LOW25, ymax=HIGH75), fill="grey65") +
  geom_line(aes(x=DOY, y=MEDIAN), linetype="dashed") +
  geom_line(data=dat.ghcn19[dat.ghcn19$YEAR==2026,], aes(x=DOY, y=GDD5.cum), color="red3") +
  labs(title="Cumulative Growing Degree Days", subtitle="Red = 2026, dashed = 2008-2024 median, grey = normal range", y="Cumulative GDD5", x="Month") +
  scale_x_continuous(breaks=month.start, labels=month.abb) +
  theme_classic()
dev.off()

#precipitation
dat.ghcn22 <- calc.normal(dat=dat.ghcn19[dat.ghcn19$YEAR<2026,], VAR="PRCP.cum")
summary(dat.ghcn22)

png(file.path(path.figs,"2026_Precipitation_vs_Normal.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn22) +
  geom_ribbon(aes(x=DOY, ymin=LOW10, ymax=HIGH90), fill="grey85") +
  geom_ribbon(aes(x=DOY, ymin=LOW25, ymax=HIGH75), fill="grey65") +
  geom_line(aes(x=DOY, y=MEDIAN), linetype="dashed") +
  geom_line(data=dat.ghcn19[dat.ghcn19$YEAR==2026,], aes(x=DOY, y=PRCP.cum), color="red3") +
  labs(title="Cumulative Precipitation", subtitle="Red = 2026, dashed = 2008-2026 median, grey = normal range", y="Precipitation in mm", x="Month") +
  scale_x_continuous(breaks=month.start, labels=month.abb) +
  theme_classic()
dev.off()

#water balance, the line goes down when more water evaporates than falls as rain
dat.ghcn23 <- calc.normal(dat=dat.ghcn19[dat.ghcn19$YEAR<2026,], VAR="WATER.cum")
summary(dat.ghcn23)

png(file.path(path.figs,"2026_Water_Balance_vs_Normal.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn23) +
  geom_ribbon(aes(x=DOY, ymin=LOW10, ymax=HIGH90), fill="grey85") +
  geom_ribbon(aes(x=DOY, ymin=LOW25, ymax=HIGH75), fill="grey65") +
  geom_line(aes(x=DOY, y=MEDIAN), linetype="dashed") +
  geom_line(data=dat.ghcn19[dat.ghcn19$YEAR==2026,], aes(x=DOY, y=WATER.cum), color="red3") +
  labs(title="Cumulative Water Balance (rain minus evaporation)", subtitle="Red = 2026, dashed = 2008-2024 median, grey = normal range", y="mm", x="Month") +
  scale_x_continuous(breaks=month.start, labels=month.abb) +
  theme_classic()
dev.off()


# -------------------------------------
# Departures from normal
# -------------------------------------
#normal temperature for each day (2008-2024 average, smoothed so it isn't so jumpy)
dat.ghcn24 <- aggregate(TMEAN ~ DOY, data=dat.ghcn19[dat.ghcn19$YEAR<2026,], FUN=mean)
dat.ghcn24$TMEAN.norm <- predict(loess(TMEAN ~ DOY, data=dat.ghcn24, span=0.1))
summary(dat.ghcn24)

#matching the normal up to every day and getting the difference
dat.ghcn19$TMEAN.norm <- dat.ghcn24$TMEAN.norm[match(dat.ghcn19$DOY, dat.ghcn24$DOY)]
dat.ghcn19$ANOM <- dat.ghcn19$TMEAN - dat.ghcn19$TMEAN.norm
dat.ghcn19$ANOM7 <- dat.ghcn19$TMEAN7 - dat.ghcn19$TMEAN.norm
summary(dat.ghcn19)

#daily bars for 2026
png(file.path(path.figs,"2026_Daily_Temperature_Departure.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.ghcn19[dat.ghcn19$YEAR==2026,]) +
  geom_col(aes(x=DOY, y=ANOM, fill=ANOM>0)) +
  geom_hline(yintercept=0) +
  scale_fill_manual(values=c("steelblue", "firebrick"), labels=c("Colder than normal", "Warmer than normal"), name=NULL) +
  labs(title="2026 Daily Temperature Compared to Normal", subtitle="Normal = 2008-2024 average", y="Difference from normal (deg. C)", x="Month") +
  scale_x_continuous(breaks=month.start, labels=month.abb) +
  theme_classic() +
  theme(legend.position="bottom")
dev.off()

#every year at once, one row per year
png(file.path(path.figs,"2026_Temperature_Departure_All_Years.png"), height=5, width=6, units="in", res=320)
ggplot(data=dat.ghcn19) +
  geom_tile(aes(x=DOY, y=as.factor(YEAR), fill=ANOM7)) +
  #squish keeps really warm or cold days from going grey
  scale_fill_gradient2(low="steelblue", mid="white", high="firebrick", midpoint=0, limits=c(-8, 8), oob=scales::squish, name="deg. C from\nnormal") +
  labs(title="Temperature Compared to Normal (7 day average)", subtitle="Normal = 2008-2024 average", y="Year", x="Month") +
  scale_x_continuous(breaks=month.start, labels=month.abb, expand=c(0, 0)) +
  theme_classic()
dev.off()


# -------------------------------------
# Year x month heat maps
# -------------------------------------
#monthly average temperature and total precipitation for every year
dat.ghcn25 <- aggregate(TMEAN ~ MONTH + YEAR, data=dat.ghcn19, FUN=mean)
dat.ghcn26 <- aggregate(PRCP ~ MONTH + YEAR, data=dat.ghcn19, FUN=sum)
dat.ghcn27 <- aggregate(DOY ~ MONTH + YEAR, data=dat.ghcn19, FUN=length)
names(dat.ghcn27) <- c("MONTH", "YEAR", "DAYS")
dat.ghcn25 <- merge(dat.ghcn25, dat.ghcn26)
dat.ghcn25 <- merge(dat.ghcn25, dat.ghcn27)
#getting rid of months that aren't over yet
dat.ghcn25 <- dat.ghcn25[dat.ghcn25$DAYS>=28,]
summary(dat.ghcn25)

#normal for each month, then how far off each month was
dat.ghcn28 <- aggregate(cbind(TMEAN, PRCP) ~ MONTH, data=dat.ghcn25[dat.ghcn25$YEAR<2026,], FUN=mean)
names(dat.ghcn28) <- c("MONTH", "TMEAN.norm", "PRCP.norm")
dat.ghcn25 <- merge(dat.ghcn25, dat.ghcn28)
dat.ghcn25$T.ANOM <- dat.ghcn25$TMEAN - dat.ghcn25$TMEAN.norm
dat.ghcn25$PRCP.PCT <- dat.ghcn25$PRCP/dat.ghcn25$PRCP.norm*100
summary(dat.ghcn25)

#temperature
png(file.path(path.figs,"2026_Monthly_Temperature_Heatmap.png"), height=5, width=6, units="in", res=320)
ggplot(data=dat.ghcn25) +
  geom_tile(aes(x=as.factor(MONTH), y=as.factor(YEAR), fill=T.ANOM), color="white") +
  geom_text(aes(x=as.factor(MONTH), y=as.factor(YEAR), label=round(T.ANOM, 1)), size=2.5) +
  #black outline around 2026
  geom_tile(data=dat.ghcn25[dat.ghcn25$YEAR==2026,], aes(x=as.factor(MONTH), y=as.factor(YEAR)), fill=NA, color="black") +
  scale_fill_gradient2(low="steelblue", mid="white", high="firebrick", midpoint=0, limits=c(-4, 4), oob=scales::squish, name="deg. C from\nnormal") +
  scale_x_discrete(labels=month.abb) +
  labs(title="Monthly Temperature Compared to Normal", subtitle="Normal = 2008-2024 average", y="Year", x="Month") +
  theme_classic()
dev.off()

#precipitation
png(file.path(path.figs,"2026_Monthly_Precipitation_Heatmap.png"), height=5, width=6, units="in", res=320)
ggplot(data=dat.ghcn25) +
  geom_tile(aes(x=as.factor(MONTH), y=as.factor(YEAR), fill=PRCP.PCT), color="white") +
  geom_text(aes(x=as.factor(MONTH), y=as.factor(YEAR), label=round(PRCP.PCT)), size=2.5) +
  geom_tile(data=dat.ghcn25[dat.ghcn25$YEAR==2026,], aes(x=as.factor(MONTH), y=as.factor(YEAR)), fill=NA, color="black") +
  scale_fill_gradient2(low="sienna", mid="white", high="seagreen4", midpoint=100, limits=c(0, 200), oob=scales::squish, name="% of\nnormal") +
  scale_x_discrete(labels=month.abb) +
  labs(title="Monthly Precipitation Compared to Normal", subtitle="Normal = 2008-2024 average", y="Year", x="Month") +
  theme_classic()
dev.off()


# -------------------------------------
# Seasonal rankings
# -------------------------------------
dat.ghcn29 <- dat.ghcn19[ ,c("YEAR", "MONTH", "DOY", "TMEAN", "PRCP")]
dat.ghcn29$SEASON <- ifelse(dat.ghcn29$MONTH %in% c(12, 1, 2), "Winter",
                            ifelse(dat.ghcn29$MONTH %in% 3:5, "Spring",
                                   ifelse(dat.ghcn29$MONTH %in% 6:8, "Summer", "Fall")))
#December counts toward the next year's winter (winter 2026 = Dec 2024 - Feb 2026)
dat.ghcn29$S.YEAR <- ifelse(dat.ghcn29$MONTH==12, dat.ghcn29$YEAR+1, dat.ghcn29$YEAR)

dat.seasons <- aggregate(TMEAN ~ SEASON + S.YEAR, data=dat.ghcn29, FUN=mean)
dat.ghcn30 <- aggregate(PRCP ~ SEASON + S.YEAR, data=dat.ghcn29, FUN=sum)
dat.ghcn31 <- aggregate(DOY ~ SEASON + S.YEAR, data=dat.ghcn29, FUN=length)
names(dat.ghcn31) <- c("SEASON", "S.YEAR", "DAYS")
dat.seasons <- merge(dat.seasons, dat.ghcn30)
dat.seasons <- merge(dat.seasons, dat.ghcn31)
#only keeping full seasons
dat.seasons <- dat.seasons[dat.seasons$DAYS>=88,]

#ranking each season against the other years, 1 = warmest or wettest
dat.seasons$RANK.WARMEST <- NA
dat.seasons$RANK.WETTEST <- NA
dat.seasons$N.YEARS <- NA
for(S in unique(dat.seasons$SEASON)){
  rows.s <- which(dat.seasons$SEASON==S)
  dat.seasons$RANK.WARMEST[rows.s] <- rank(-dat.seasons$TMEAN[rows.s], ties.method="min")
  dat.seasons$RANK.WETTEST[rows.s] <- rank(-dat.seasons$PRCP[rows.s], ties.method="min")
  dat.seasons$N.YEARS[rows.s] <- length(rows.s)
}
dat.seasons$TMEAN <- round(dat.seasons$TMEAN, 1)
dat.seasons$PRCP <- round(dat.seasons$PRCP, 0)
summary(dat.seasons)

#where 2026 falls
dat.seasons[dat.seasons$S.YEAR==2026,]


# -------------------------------------
# Freeze-free season and late freezes
# -------------------------------------
#going year by year to find the last spring freeze, first fall freeze, and when it warmed up in spring
#warmed up = GDD5 reached 100, which is a rough leaf out point, change it to match our leaf out data
dat.frost <- data.frame()
for(YR in unique(dat.ghcn19$YEAR)){
  dat.yr <- dat.ghcn19[dat.ghcn19$YEAR==YR,]
  
  spring.freezes <- dat.yr$DOY[which(dat.yr$MONTH<7 & dat.yr$TMIN<=0)]
  fall.freezes <- dat.yr$DOY[which(dat.yr$MONTH>=7 & dat.yr$TMIN<=0)]
  warm.days <- dat.yr$DOY[which(dat.yr$GDD5.cum>=100)]
  
  dat.tmp <- data.frame(YEAR=YR,
                        LAST.SPRING=if(length(spring.freezes)>0) max(spring.freezes) else NA,
                        FIRST.FALL=if(length(fall.freezes)>0) min(fall.freezes) else NA,
                        WARMUP=if(length(warm.days)>0) min(warm.days) else NA,
                        LATE.FREEZES=sum(dat.yr$MONTH<7 & dat.yr$GDD5.cum>=100 & dat.yr$TMIN<=0, na.rm=T))
  dat.frost <- rbind(dat.frost, dat.tmp)
}
dat.frost$FREEZE.FREE <- dat.frost$FIRST.FALL - dat.frost$LAST.SPRING
summary(dat.frost)
dat.frost

#freeze-free season
png(file.path(path.figs,"2026_Freeze_Free_Season.png"), height=5, width=6, units="in", res=320)
ggplot(data=dat.frost) +
  geom_segment(aes(x=LAST.SPRING, xend=FIRST.FALL, y=as.factor(YEAR), yend=as.factor(YEAR)), color="grey60", linewidth=2.5) +
  geom_segment(data=dat.frost[dat.frost$YEAR==2026,], aes(x=LAST.SPRING, xend=FIRST.FALL, y=as.factor(YEAR), yend=as.factor(YEAR)), color="red3", linewidth=2.5) +
  geom_text(aes(x=FIRST.FALL, y=as.factor(YEAR), label=paste(FREEZE.FREE, "days")), hjust=-0.1, size=2.5) +
  labs(title="Freeze-Free Season", subtitle="Last spring freeze to first fall freeze (low of 0 deg. C or colder)", y="Year", x="Month") +
  scale_x_continuous(breaks=month.start, labels=month.abb) +
  coord_cartesian(xlim=c(60, 365)) +
  theme_classic()
dev.off()

#late freezes, the blue bar runs from when it warmed up to the last freeze and the number is how many freezes came after it warmed up
png(file.path(path.figs,"2026_Late_Freezes.png"), height=5, width=6, units="in", res=320)
ggplot(data=dat.frost) +
  geom_segment(data=dat.frost[dat.frost$LATE.FREEZES>0,], aes(x=WARMUP, xend=LAST.SPRING, y=as.factor(YEAR), yend=as.factor(YEAR)), color="steelblue", linewidth=1.5) +
  geom_point(aes(x=WARMUP, y=as.factor(YEAR), shape="Warmed up (GDD5 = 100)"), size=2.5) +
  geom_point(aes(x=LAST.SPRING, y=as.factor(YEAR), shape="Last spring freeze"), size=2.5) +
  geom_text(data=dat.frost[dat.frost$LATE.FREEZES>0,], aes(x=LAST.SPRING, y=as.factor(YEAR), label=LATE.FREEZES), hjust=-0.8, size=2.5, color="steelblue") +
  scale_shape_manual(values=c("Last spring freeze"=16, "Warmed up (GDD5 = 100)"=1), name=NULL) +
  labs(title="Freezes After Spring Warm Up", y="Year", x="Month") +
  scale_x_continuous(breaks=month.start, labels=month.abb) +
  coord_cartesian(xlim=c(60, 182)) +
  theme_classic() +
  theme(legend.position="bottom")
dev.off()


# -------------------------------------
# Stress counts: hot days, dry spells, heavy rain
# -------------------------------------
#only counting up to the last day we have for 2026 so a year that isn't over yet is compared fairly
dat.ghcn32 <- dat.ghcn19[dat.ghcn19$DOY <= max(dat.ghcn19$DOY[dat.ghcn19$YEAR==2026]),]
dat.ghcn32$HOT <- ifelse(dat.ghcn32$TMAX>=32.2, 1, 0)     #90 F or hotter
dat.ghcn32$HEAVY <- ifelse(dat.ghcn32$PRCP>=25.4, 1, 0)   #1 inch of rain or more
summary(dat.ghcn32)

dat.stress <- aggregate(HOT ~ YEAR, data=dat.ghcn32, FUN=sum)
dat.ghcn33 <- aggregate(HEAVY ~ YEAR, data=dat.ghcn32, FUN=sum)
#longest dry spell during the growing season (April - October)
dat.ghcn34 <- aggregate(DaysNoRain ~ YEAR, data=dat.ghcn32[dat.ghcn32$MONTH %in% 4:10,], FUN=max)
dat.stress <- merge(dat.stress, dat.ghcn33)
dat.stress <- merge(dat.stress, dat.ghcn34)
summary(dat.stress)
dat.stress

#hot days
png(file.path(path.figs,"2026_Hot_Days.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.stress) +
  geom_col(aes(x=as.factor(YEAR), y=HOT, fill=YEAR==2026)) +
  scale_fill_manual(values=c("grey70", "red3"), guide="none") +
  labs(title="Hot Days (90 F or hotter)", y="Number of days", x="Year") +
  theme_classic() +
  theme(axis.text.x=element_text(angle=90))
dev.off()

#longest dry spell
png(file.path(path.figs,"2026_Longest_Dry_Spell.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.stress) +
  geom_col(aes(x=as.factor(YEAR), y=DaysNoRain, fill=YEAR==2026)) +
  scale_fill_manual(values=c("grey70", "red3"), guide="none") +
  labs(title="Longest Dry Spell, April - October", subtitle="Days in a row with less than 1 mm of rain", y="Days", x="Year") +
  theme_classic() +
  theme(axis.text.x=element_text(angle=90))
dev.off()

#heavy rain days
png(file.path(path.figs,"2026_Heavy_Rain_Days.png"), height=4, width=6, units="in", res=320)
ggplot(data=dat.stress) +
  geom_col(aes(x=as.factor(YEAR), y=HEAVY, fill=YEAR==2026)) +
  scale_fill_manual(values=c("grey70", "red3"), guide="none") +
  labs(title="Heavy Rain Days (1 inch or more)", y="Number of days", x="Year") +
  theme_classic() +
  theme(axis.text.x=element_text(angle=90))
dev.off()


