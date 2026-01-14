library(patchwork)
library(dplyr)
library(ggplot2)
library(tidyr)
library(data.table)
install.packages("visreg")
library("visreg")
install.packages("metafor")
library(metafor)
library(tidyverse)
library(mgcv)
install.packages("readr")
library(readr)
library(sf)
library(biscale)
library(cowplot)
install.packages("data.table",
                 repos="http://R-Forge.R-project.org")
library(data.table)
library(scales) # For date formatting


if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("UrbanInstitute/urbnthemes")
library(urbnthemes)
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("UrbanInstitute/urbnmapr")
library(urbnmapr)

install.packages("metR")
library(metR)

install.packages("scales")
library(scales)

install.packages("RColorBrewer")
library(RColorBrewer)

install.packages("tibble")
library(tibble)

install.packages("colorspace")
library(colorspace)

#### total population IRR plot based on the 25000 population cutoff
install.packages("forcats")
library(forcats)  # Make sure to load the forcats library for fct_relevel
library(sf)



### load the raw data in, this is based on death certificates 
file_path <- "/Users/mohamma6/desktop/Research UAB/NCHS Data/Mortality/MortData0020.csv"
nchs <- read.csv(file_path)
head(nchs)
colnames(nchs)

#We need Suicide and years between 2000-2018

nchs18 <- nchs[nchs$Year<=2018,]
summary(nchs18)
B<-sort(unique(nchs$ICD10))
tail(B, 500)


# Define the ICD10 codes for firearm and nonfirearm suicides
firearm_codes <- c("X72", "X73", "X74")
nonfirearm_codes <- c("X60", "X61", "X62", "X63", "X64", "X65", "X66", "X67", "X68", "X69",
                      "X70", "X71", "X75", "X76", "X77", "X78", "X79", "X80", "X81", "X82", 
                      "X83", "X84", "Y87")
all_suicide_codes <- c(firearm_codes, nonfirearm_codes)


# Create the firearm_suicide and nonfirearm_suicide columns
nchs18X <- nchs18 %>%
  mutate(
    Firearm_Suicide = ifelse(ICD10 %in% firearm_codes, 1, 0),
    Non_Firearm_Suicide = ifelse(ICD10 %in% nonfirearm_codes, 1, 0),
    Total_Suicide = ifelse(ICD10 %in% all_suicide_codes, 1, 0)
  )

# Check the result
head(nchs18X)

nchs18Xage <- nchs18X %>%
  mutate(
    AgeGr = case_when(
      Age < 20 ~ 1,
      Age >= 20 & Age <= 39 ~ 2,
      Age >= 40 & Age <= 64 ~ 3,
      Age >= 65 ~ 4
    )
  )


suicAgg <- nchs18Xage %>%
  group_by(FIPS5d, Year, MonthofDeath, AgeGr, RaceRecode, Sex) %>%
  summarise(
    Firearm_Suicide = sum(Firearm_Suicide, na.rm = TRUE),
    Non_Firearm_Suicide = sum(Non_Firearm_Suicide, na.rm = TRUE),
    Total_Suicide = sum(Total_Suicide, na.rm = TRUE)
  ) %>%
  ungroup()

# Check the result
head(suicAgg)
summary(suicAgg)

yearly_suicides <- suicAgg %>%
  group_by(Year) %>%
  summarise(Total_Suicide = sum(Total_Suicide, na.rm = TRUE))

# Plot for testing the data
ggplot(yearly_suicides, aes(x=Year, y=Total_Suicide)) +
  geom_line() +
  geom_point() +
  labs(title="Total Suicides vs. Year", 
       x="Year", y="Total Suicides") +
  theme_minimal()



allrace <-1:3
allsex <- c("M","F")
allage<- 1:4


unique_counties <- unique(suicAgg$FIPS5d)

all_dates <- seq(as.Date("2000-01-01"), as.Date("2018-12-01"), by = "month")


complete_data <- expand.grid(FIPS5d = unique_counties, Date = all_dates, AgeGr = allage, RaceRecode = allrace, Sex = allsex) %>%
  mutate(Year = as.integer(format(Date, "%Y")),
         MonthofDeath = as.integer(format(Date, "%m"))) %>%
  dplyr::select(-Date)



final_data <- complete_data %>%
  left_join(suicAgg, by = c("FIPS5d", "Year", "MonthofDeath","AgeGr", "RaceRecode","Sex"))

summary(final_data)
# Fill missing values in the suicide columns with 0
final_data[is.na(final_data)] <- 0

yearly_suicides <- final_data %>%
  group_by(Year) %>%
  summarise(Total_Suicide = sum(Total_Suicide, na.rm = TRUE))

# Plot for testing the data
ggplot(yearly_suicides, aes(x=Year, y=Total_Suicide)) +
  geom_line() +
  geom_point() +
  labs(title="Total Suicides vs. Year2", 
       x="Year", y="Total Suicides") +
  theme_minimal()

file_path <- "/Users/mohamma6/desktop/Research UAB/Drought and Suicide Manuscript/Data/us.1969_2020.19ages.adjusted.txt"
# Define the variable specifications 2000-2002
variable_specs <- list(
  Year = c(1, 4),
  STATEFips = c(7, 2),
  CntyFips = c(9, 3),
  Race = c(14,1),
  Sex = c(16,1),
  Age = c(17, 2),
  Population = c(19, 8)
)

column_starts <- sapply(variable_specs, "[", 1) 
column_widths <- sapply(variable_specs, "[", 2)
column_ends <- column_starts + column_widths - 1

CntyPop <- read_fwf(file_path, fwf_positions(start = column_starts, end = column_ends))
colnames(CntyPop) <- c("Year", "STATEFips", "CntyFips", "Race","Sex","Age", "Population")

# change the race to match with death data

CntyPop2 <- CntyPop %>%
  mutate(
    Race = case_when(
      Race == 1 ~ 1,
      Race == 2 ~ 3,
      Race == 3 ~ 2,
    ),
    Sex = case_when(
      Sex == 1 ~ "M",
      Sex == 2 ~ "F",
      
    )
  )

summary(CntyPop)
CntyPop2 <- CntyPop2[!(CntyPop2$Age=="00"),]

# assign the age group to teh popualtion data

CntyPop3 <- CntyPop2 %>%
  mutate(AgeGr = case_when(
    Age %in% c("01","02", "03", "04") ~ 1,                  
    Age %in% c("05","06", "07", "08") ~ 2,                  
    Age %in% c("09","10", "11", "12", "13") ~ 3,                  
    Age %in% c("14","15","16","17","18") ~ 4,                  
  ))

CntyPop3$Population <- as.numeric(CntyPop3$Population)

CntyPop3 <- CntyPop3 %>%
  mutate(fips5d = paste0(STATEFips, CntyFips))

agg_population <- CntyPop3 %>%
  group_by(fips5d, AgeGr, Sex, Race, Year) %>%
  summarise(Total_Population = sum(as.numeric(Population), na.rm = TRUE)) %>%
  ungroup()

agg_population <- agg_population[!(agg_population$Year<2000),]
agg_population <- agg_population[!(agg_population$Year>2018),]
agg_population <- agg_population[(!agg_population$fips5d==99999),]
summary(agg_population)

# test for the population data by polotting LA population from 2000-2018
la_yearly_population <- agg_population %>%
  filter(fips5d == "24009") %>%
  group_by(Year) %>%
  summarise(Total_Population = sum(Total_Population)) %>%
  ungroup()

# Plotting
ggplot(la_yearly_population, aes(x = Year, y = Total_Population/1000000)) +
  geom_line() +
  geom_point() +
  labs(title = "Yearly Population in LA County",
       x = "Year",
       y = "Population") +
  theme_minimal()

final_data <- final_data %>%
  rename(
    fips5d = FIPS5d,
    Year = Year,
    AgeGr = AgeGr,
    Race= RaceRecode,
    Sex = Sex)

agg_population$fips5d <- as.integer(agg_population$fips5d)
final_data$Race <-as.numeric(final_data$Race)
final_data$Year <-as.numeric(final_data$Year)
merged_data <- merge(final_data, agg_population, by = c("fips5d", "AgeGr", "Race", "Sex", "Year"), all = TRUE)
summary(merged_data)
summary(final_data)
summary(agg_population)
test <- merged_data[is.na(merged_data$Total_Population),]
summary(test)
A <- unique(test$fips5d)
B <- unique(agg_population$fips5d)
merged_data <-merged_data[!is.na(merged_data$MonthofDeath),]
test6 <- agg_population[(agg_population$fips5d==12025 & agg_population$AgeGr==3 &agg_population$Race==1 &agg_population$Sex=="F"),]
merged_data <-merged_data[!is.na(merged_data$Total_Population),]
summary(merged_data)

nchs_urb <- read.csv("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NCHSURCodes2013.csv", stringsAsFactors = FALSE)


# Creating label variables
nchs_urb <- nchs_urb %>%
  mutate(
    X2013.label = case_when(
      X2013.code %in% c(1, 2, 3, 4) ~ "metro",
      X2013.code %in% c(5, 6) ~ "nonmetro",
      TRUE ~ "unknown"
    ),
    X2006.label = case_when(
      X2006.code %in% c(1, 2, 3, 4) ~ "metro",
      X2006.code %in% c(5, 6) ~ "nonmetro",
      TRUE ~ "unknown"
    )
  )

nchs_urb <- nchs_urb[c("FIPS.code","State.Abr.","County.name","X2013.label","X2006.label")]




#################################################

changed_counties <- nchs_urb %>%
  filter(X2006.label == "nonmetro" & X2013.label == "metro") %>%
  nrow()

print(changed_counties)

merged_data2 <- merged_data %>%
  left_join(nchs_urb, by = c("fips5d" = "FIPS.code"))

merged_data2 <- merged_data2 %>%
  mutate(
    urbanicity = case_when(
      Year %in% 2000:2009 ~ X2006.label,
      TRUE ~ X2013.label
    )
  )
summary(merged_data2)




colnames(merged_data2)<- c("fips5d","AgeGr","Race","Sex","Year","Month",
                           "Firearm_Suicide","Non_Firearm_Suicide", "Total_Suicide","Population","State.Abr.",
                           "County.name","X2013.label","X2006.label","X2013.Binary")

Dtn <- merged_data2
##########################################################################  Cleaning DATA
##########################################################################  Cleaning DATA

substrRight <- function(x, n){
  substr(x, nchar(x)-n+1, nchar(x))
}


Temp<-readRDS("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/monthly_weather_airpoll_mort_USDM.rds")
varlist2 <- c( "fips","month","year","AgeGr","Sex","Race","State","cntfips","tmax","tmin","tmean","tmean_anomaly")
Tempn <- Temp[varlist2]

rm(eddi)
eddi <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/eddi-ALL.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)

eddi$Date <- as.character(eddi$Date)
eddi$Year <- as.numeric(substr(eddi$Date, 1, 4))
eddi$Month <- substrRight(eddi$Date,2)
eddi$Season <-NA
eddi$Season[eddi$Month=="12" |eddi$Month=="01" |eddi$Month=="02"] <-1
eddi$Season[eddi$Month=="03" |eddi$Month=="04" |eddi$Month=="05"] <-2
eddi$Season[eddi$Month=="06" |eddi$Month=="07" |eddi$Month=="08"] <-3
eddi$Season[eddi$Month=="09" |eddi$Month=="10" |eddi$Month=="11"] <-4


### adding binary vars 
# to find the drought and wet years, overlapping time series with a shift function
shift <- function(x, n, invert=FALSE, default=NA){
  stopifnot(length(x)>=n)
  if(n==0){
    return(x)
  }
  n <- ifelse(invert, n*(-1), n)
  if(n<0){
    n <- abs(n)
    forward=FALSE
  }else{
    forward=TRUE
  }
  if(forward){
    return(c(rep(default, n), x[seq_len(length(x)-n)]))
  }
  if(!forward){
    return(c(x[seq_len(length(x)-n)+n], rep(default, n)))
  }
}

eddi$dr_bin_1[eddi$eddi_01.cat=="ED1" | eddi$eddi_01.cat=="ED2" |eddi$eddi_01.cat=="ED3"|eddi$eddi_01.cat=="ED4"]<-1 
eddi$dr_bin_1[eddi$eddi_01.cat=="EW1" | eddi$eddi_01.cat=="EW2" |eddi$eddi_01.cat=="EW3"|eddi$eddi_01.cat=="EW4"]<--1
eddi$dr_bin_1[eddi$eddi_01.cat=="ED0" | eddi$eddi_01.cat=="EW0" |eddi$eddi_01.cat=="-1"]<-0
#unique(eddi$eddi_01.cat)
#"-1"  "ED1" "ED0" "ED2" "ED3" "EW1" "EW0" "EW2" "ED4" "EW3" "EW4"
eddi$dr_bin_1_n[eddi$eddi_01.cat=="ED0" |eddi$eddi_01.cat=="-1"|eddi$eddi_01.cat=="EW1"|eddi$eddi_01.cat=="EW2"|eddi$eddi_01.cat=="EW3"|eddi$eddi_01.cat=="EW4"|eddi$eddi_01.cat=="EW0"]<-0 
eddi$dr_bin_1_n[eddi$eddi_01.cat=="ED1"]<-1 
eddi$dr_bin_1_n[eddi$eddi_01.cat=="ED2"]<-2 
eddi$dr_bin_1_n[eddi$eddi_01.cat=="ED3"]<-3 
eddi$dr_bin_1_n[eddi$eddi_01.cat=="ED4"]<-4 

county <- unique(eddi$FIPS)
#tstak <- eddi[eddi$FIPS==1001,]
eddi$dr_bin_1_wnd <- NULL
eddi$dr_bin_6_wnd <- NULL
eddi$dr_bin_12_wnd <- NULL
for (i in 1:length(county)){
  A <- eddi$dr_bin_1[eddi$FIPS==county[i]]
  A2 <- t(A)
  Alag1<-shift(A2, 1)
  
  Ap <- A2 + Alag1
  
  for (j in 2:239){
    if (Ap[j+1]==2 & Ap[j]!=2){Ap[j]=2}
    if (Ap[j+1]==-2 & Ap[j]!=-2){Ap[j]=-2}
  }
  Ap[1]<-0
  
  if(Ap[240]==2&Ap[239]!=2){Ap[240]=2}
  if(Ap[240]==-2&Ap[239]!=-2){Ap[240]=-2}  
  
  Ap[Ap ==1 | Ap==0 | Ap==-1]<- 0
  Ap[Ap ==2]<- 1
  Ap[Ap==-2]<--1
  
  eddi$dr_bin_1_wnd[eddi$FIPS==county[i]]<-Ap
  #t1p[i,4:423]<-Ap
}

for (i in 1:length(county)){
  H<-NULL
  A <- eddi$dr_bin_1_wnd[eddi$FIPS==county[i]]
  B<- eddi$dr_bin_1_n[eddi$FIPS==county[i]]
  A2 <- t(A)
  B2 <- t(B)
  C<-A2*B2
  H[1]<-C[1]
  
  for (j in 2:240){
    H[j][C[j]==0]<-0
    H[j][C[j]!=0]<- H[j-1]+C[j]
  }
  
  eddi$CDI1[eddi$FIPS==county[i]]<-H
}


eddi$dr_bin_6[eddi$eddi_06.cat=="ED1" | eddi$eddi_06.cat=="ED2" |eddi$eddi_06.cat=="ED3"|eddi$eddi_06.cat=="ED4"]<-1 
eddi$dr_bin_6[eddi$eddi_06.cat=="EW1" | eddi$eddi_06.cat=="EW2" |eddi$eddi_06.cat=="EW3"|eddi$eddi_06.cat=="EW4"]<--1
eddi$dr_bin_6[eddi$eddi_06.cat=="ED0" | eddi$eddi_06.cat=="EW0" |eddi$eddi_06.cat=="-1"]<-0
#unique(eddi$eddi_06.cat)
#"-1"  "ED1" "ED0" "ED2" "ED3" "EW1" "EW0" "EW2" "ED4" "EW3" "EW4"
eddi$dr_bin_6_n[eddi$eddi_06.cat=="ED0" |eddi$eddi_06.cat=="-1"|eddi$eddi_06.cat=="EW1"|eddi$eddi_06.cat=="EW2"|eddi$eddi_06.cat=="EW3"|eddi$eddi_06.cat=="EW4"|eddi$eddi_06.cat=="EW0"]<-0 
eddi$dr_bin_6_n[eddi$eddi_06.cat=="ED1"]<-1 
eddi$dr_bin_6_n[eddi$eddi_06.cat=="ED2"]<-2 
eddi$dr_bin_6_n[eddi$eddi_06.cat=="ED3"]<-3 
eddi$dr_bin_6_n[eddi$eddi_06.cat=="ED4"]<-4 

for (i in 1:length(county)){
  A <- eddi$dr_bin_6[eddi$FIPS==county[i]]
  A2 <- t(A)
  Alag1<-shift(A2, 1)
  Ap <- A2 + Alag1
  for (j in 2:239){
    if (Ap[j+1]==2 & Ap[j]!=2){Ap[j]=2}
    if (Ap[j+1]==-2 & Ap[j]!=-2){Ap[j]=-2}
  }
  Ap[1]<-0
  
  if(Ap[240]==2&Ap[239]!=2){Ap[240]=2}
  if(Ap[240]==-2&Ap[239]!=-2){Ap[240]=-2}  
  
  Ap[Ap ==1 | Ap==0 | Ap==-1]<- 0
  Ap[Ap ==2]<- 1
  Ap[Ap==-2]<--1
  
  eddi$dr_bin_6_wnd[eddi$FIPS==county[i]]<-Ap
}
for (i in 1:length(county)){
  H<-NULL
  A <- eddi$dr_bin_6_wnd[eddi$FIPS==county[i]]
  B<- eddi$dr_bin_6_n[eddi$FIPS==county[i]]
  A2 <- t(A)
  B2 <- t(B)
  C<-A2*B2
  H[1]<-C[1]
  
  for (j in 2:240){
    H[j][C[j]==0]<-0
    H[j][C[j]!=0]<- H[j-1]+C[j]
  }
  eddi$CDI6[eddi$FIPS==county[i]]<-H
}

eddi$dr_bin_12[eddi$eddi_12.cat=="ED1" | eddi$eddi_12.cat=="ED2" |eddi$eddi_12.cat=="ED3"|eddi$eddi_12.cat=="ED4"]<-1 
eddi$dr_bin_12[eddi$eddi_12.cat=="EW1" | eddi$eddi_12.cat=="EW2" |eddi$eddi_12.cat=="EW3"|eddi$eddi_12.cat=="EW4"]<--1
eddi$dr_bin_12[eddi$eddi_12.cat=="ED0" | eddi$eddi_12.cat=="EW0" |eddi$eddi_12.cat=="-1"]<-0

#unique(eddi$eddi_12.cat)
#"-1"  "ED1" "ED0" "ED2" "ED3" "EW1" "EW0" "EW2" "ED4" "EW3" "EW4"
eddi$dr_bin_12_n[eddi$eddi_12.cat=="ED0" |eddi$eddi_12.cat=="-1"|eddi$eddi_12.cat=="EW1"|eddi$eddi_12.cat=="EW2"|eddi$eddi_12.cat=="EW3"|eddi$eddi_12.cat=="EW4"|eddi$eddi_12.cat=="EW0"]<-0 
eddi$dr_bin_12_n[eddi$eddi_12.cat=="ED1"]<-1 
eddi$dr_bin_12_n[eddi$eddi_12.cat=="ED2"]<-2 
eddi$dr_bin_12_n[eddi$eddi_12.cat=="ED3"]<-3 
eddi$dr_bin_12_n[eddi$eddi_12.cat=="ED4"]<-4 

for (i in 1:length(county)){
  A <- eddi$dr_bin_12[eddi$FIPS==county[i]]
  A2 <- t(A)
  Alag1<-shift(A2, 1)
  
  Ap <- A2 + Alag1
  
  for (j in 2:239){
    if (Ap[j+1]==2 & Ap[j]!=2){Ap[j]=2}
    if (Ap[j+1]==-2 & Ap[j]!=-2){Ap[j]=-2}
  }
  Ap[1]<-0
  
  if(Ap[240]==2&Ap[239]!=2){Ap[240]=2}
  if(Ap[240]==-2&Ap[239]!=-2){Ap[240]=-2}  
  
  Ap[Ap ==1 | Ap==0 | Ap==-1]<- 0
  Ap[Ap ==2]<- 1
  Ap[Ap==-2]<--1
  
  eddi$dr_bin_12_wnd[eddi$FIPS==county[i]]<-Ap
}

for (i in 1:length(county)){
  H<-NULL
  A <- eddi$dr_bin_12_wnd[eddi$FIPS==county[i]]
  B<- eddi$dr_bin_12_n[eddi$FIPS==county[i]]
  A2 <- t(A)
  B2 <- t(B)
  C<-A2*B2
  H[1]<-C[1]
  time<-NULL
  time[1]<-1
  for (j in 2:240){
    H[j][C[j]==0]<-0
    H[j][C[j]!=0]<- H[j-1]+C[j]
    time[j]<-j
  }
  eddi$CDI12[eddi$FIPS==county[i]]<-H
  eddi$time[eddi$FIPS==county[i]]<-time
}



# test for CDI
test <- eddi[eddi$FIPS==31055,c("FIPS","eddi_12.raw","eddi_12.cat","eddi_12.usdm","Year","Month","Season","dr_bin_12","dr_bin_12_n","dr_bin_12_wnd", "CDI12")]
# adding the CDI/2 thresholds for worsening vs improving labels


for (i in 1:length(county)){
  A <- NULL
  A <- data.table(eddi$CDI1[eddi$FIPS==county[i]])
  A[, CDT1:= max(V1)/2, by=rleid(V1==0)]
  A$Dstatus1[A$V1 <= A$CDT1]<-"Worsening"
  A$Dstatus1[A$V1 > A$CDT1]<-"Improving"
  A$Dstatus1[A$V1 == 0]<- NA
  eddi$Dstatus1[eddi$FIPS==county[i]]<-A$Dstatus1
  
  B <- NULL
  B <- data.table(eddi$CDI6[eddi$FIPS==county[i]])
  B[, CDT6:= max(V1)/2, by=rleid(V1==0)]
  B$Dstatus6[B$V1 <= B$CDT6]<-"Worsening"
  B$Dstatus6[B$V1 > B$CDT6]<-"Improving"
  B$Dstatus6[B$V1 == 0]<- NA
  eddi$Dstatus6[eddi$FIPS==county[i]]<-B$Dstatus6
  
  
  C <- NULL
  C <- data.table(eddi$CDI12[eddi$FIPS==county[i]])
  C[, CDT12:= max(V1)/2, by=rleid(V1==0)]
  C$Dstatus12[C$V1 <= C$CDT12]<-"Worsening"
  C$Dstatus12[C$V1 > C$CDT12]<-"Improving"
  C$Dstatus12[C$V1 == 0]<- NA
  eddi$Dstatus12[eddi$FIPS==county[i]]<-C$Dstatus12
  
}


test <- eddi[eddi$FIPS==31011,]

test$Date <- as.Date(paste0(test$Date, "01"), format = "%Y%m%d")

# Filter data for FIPS code 31055

# Plot
ggplot(test, aes(x = Date, y = eddi_12.usdm)) +
  geom_line() +
  labs(title = "eddi_12.usdm over time for FIPS code 31055",
       x = "Date",
       y = "eddi_12.usdm") +
  theme_minimal()

######################################################################################## Figure 1


test <- eddi[eddi$FIPS==31011,]
test$Date <- as.Date(paste0(test$Date, "01"), format = "%Y%m%d")
test$Date <- as.Date(test$Date)

# Filter the data for the years 2011 to 2013
test <- test %>% 
  filter(Date >= as.Date("2011-08-01") & Date <= as.Date("2013-10-31"))

# Create an ordered factor for DroughtStatus with a numeric representation for plotting
test$DroughtStatusNumeric <- as.numeric(factor(test$eddi_12.usdm, levels = 0:4, ordered = TRUE))

# Create a new variable 'DroughtStatusCategory' that combines DroughtStatusNumeric and CDI12
test <- test %>%
  mutate(DroughtStatusCategory = case_when(
    CDI12 <= 45 & DroughtStatusNumeric %in% 2:3 ~ "Moderate to Severe (Worsening)",
    CDI12 <= 45 & DroughtStatusNumeric %in% 3:5 ~ "Severe to Exceptional (Worsening)",
    CDI12 >= 45 & DroughtStatusNumeric %in% 2:3 ~ "Moderate to Severe (Improving)",
    CDI12 >= 45 & DroughtStatusNumeric %in% 3:5 ~ "Severe to Exceptional (Improving)"
  ))

test$DroughtStatusCategory <- factor(test$DroughtStatusCategory, 
                                     levels = c("Moderate to Severe (Worsening)", 
                                                "Severe to Exceptional (Worsening)", 
                                                "Severe to Exceptional (Improving)",
                                                "Moderate to Severe (Improving)"))

# Define colors for the four categories
colors <- c(
  "Moderate to Severe (Worsening)" = "#ffffb2",
  "Severe to Exceptional (Worsening)" = "#fecc5c",
  "Severe to Exceptional (Improving)" = "#e31a1c",
  "Moderate to Severe (Improving)" = "#fd8d3c")

closest_date <- test$Date[which.min(abs(test$CDI12 - 45))]
offset_date <- as.Date("2012-10-01") -15


ggplot(test, aes(x = Date, y = DroughtStatusNumeric, fill = DroughtStatusCategory)) +
  geom_col(width = 32) +  # Adjusted width
  geom_point(color = "black", size = 3) +  # Points
  geom_vline(xintercept = offset_date, linetype = "dashed", linewidth = 1.5) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_y_continuous(breaks = 1:5, labels = c("Abnormally Dry", "Moderate", "Severe", "Extreme", "Exceptional")) +
  scale_fill_manual(values = colors) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
        axis.text.y = element_text(size = 12),
        legend.position = "right",
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 14)
  ) +
  labs(x = "", y = "EDDI-USDM Drought Status", fill = "Drought Status Category") +
  geom_segment(aes(x = as.Date("2011-08-01"), y = 0, xend = as.Date("2012-09-30"), yend = 0),
               arrow = arrow(type = "closed", ends = "both", length = unit(0.2, "inches")), linewidth = 1) +
  annotate("text", x = as.Date("2012-01-01"), y = -0.2, label = "Worsening", size = 5, hjust = 0) +
  geom_segment(aes(x = as.Date("2012-10-01"), y = 0, xend = as.Date("2013-10-31"), yend = 0),
               arrow = arrow(type = "closed", ends = "both", length = unit(0.2, "inches")), linewidth = 1) +
  annotate("text", x = as.Date("2013-06-01"), y = -0.2, label = "Improving", size = 5, hjust = 1) +
  guides(fill = guide_legend(title = "Drought Status Category"), linetype = "none")




ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Figure1LowR.jpg", width = 14, height = 6, dpi = 300)
ggsave(
  filename = "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Figure1.jpg",
  plot = last_plot(),          # or specify your plot object like plot = my_plot
  width = 14,                  # in inches
  height = 6,                  # in inches
  dpi = 600,                   # higher DPI for print journals
  units = "in",                # specify units explicitly
  device = "jpeg"              # ensures correct format
)





###############################. aggregate but remove age 1 first 

Dtn_filtered <- Dtn[Dtn$AgeGr != 1, ]


Dtn_agg <- aggregate(x = Dtn_filtered[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                     FUN = sum,
                     by = list(Dtn_filtered$fips5d,Dtn_filtered$State.Abr.,Dtn_filtered$Year,Dtn_filtered$Month))
colnames(Dtn_agg)<-c("fips5d","State.x","Year","Month","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

# the number of lines should be about 708,396 if the #of counties is 3107*19years*12mont


test1<- Dtn_agg[Dtn_agg$fips5d==8014,]
test2<- Dtn_agg[eddi$FIPS==8014,]

#add the 8014 to eddi using the 8013 vales for drought 
new_rows <- eddi %>%
  filter(FIPS == 8013) %>%
  mutate(FIPS = 8014)
eddi2 <- bind_rows(eddi, new_rows)
eddi <- eddi2
############################ MERGE
eddi$Month <- as.integer(eddi$Month)
DtDr <- merge(Dtn_agg,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)


DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]
test <- DtDr2[is.na(DtDr2$eddi_01.usdm),]
summary(DtDr2)
L <-unique(DtDr2$fips5d)




DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"


# chnage the drstatus here for different tresholds
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus180pc=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus180pc=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus180pc=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus180pc=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)



#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

#DtDr4 <- DtDr2[!is.na(DtDr2$AgeGr),]
summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
rm(DtDr3)
Tempn$month<-as.integer(Tempn$month)
Tempn$fips <- as.numeric(Tempn$fips)
Tempn <- Tempn[!(Tempn$year==1999),]

test1<- DtDr4[DtDr4$fips5d==51019,]
test2<- Tempn[Tempn$fips==51019,]

new_rows2 <- Tempn %>%
  filter(fips == 8013) %>%
  mutate(fips = 8014)
Tempn2 <- bind_rows(Tempn, new_rows2)
Tempn <- Tempn2


DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)

DtDr6 <- DtDr5[!is.na(DtDr5$Total_Suicide),]
summary(DtDr6)

DtDr6$AgeGr<-NULL

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","Season","State.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "State" ,"cntfips","tmax","tmin","tmean","tmean_anomaly")

DtDr7 <- DtDr6[Varlist3]

colnames(DtDr7)[5]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 



DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference


DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)



######################### selecting the spline knots based on combinations for all counties in the US, and then meta analysis and then will get the AIC 
library(mgcv)
library(metafor)




# Define knots
tmean_knots <- c(2,3, 4,5)
time_knots <- c(3,4,5,6)

# Prepare lists to store results
best_combinations <- vector("list", length = length(unique(DtDr4$fips5d)))
names(best_combinations) <- unique(DtDr4$fips5d)

# Loop over all counties
for (county in unique(DtDr4$fips5d)) {
  county_data <- DtDr4[DtDr4$fips5d == county, ]
  if (nrow(county_data) == 0) next
  
  # Store best AIC and combination for each county
  min_aic <- Inf
  best_combination <- NULL
  
  # Loop through all combinations of knots
  for (tmean_knot in tmean_knots) {
    for (time_knot in time_knots) {
      # Fitting the model
      gam_model <- tryCatch({
        gam(Firearm_Suicide ~ Extreme_Class_12m + Season + s(tmean, k = tmean_knot) + s(time, k = time_knot) + offset(log(Population)),
            data = county_data, family = nb(link = "log"), control = gam.control(epsilon = 1e-08, maxit = 500))
      }, error = function(e) { NULL })
      
      # Check if model converged and calculate AIC
      if (!is.null(gam_model) && gam_model$converged) {
        current_aic <- AIC(gam_model)
        if (current_aic < min_aic) {
          min_aic <- current_aic
          best_combination <- paste(tmean_knot, time_knot, sep = "-")
        }
      }
    }
  }
  
  # Assign the best combination found for the county
  best_combinations[[county]] <- best_combination
}

# Convert best combinations into a factor and calculate proportions
best_combinations <- unlist(best_combinations)
best_combinations <- factor(best_combinations, levels = paste(rep(tmean_knots, each = length(time_knots)), rep(time_knots, times = length(tmean_knots)), sep = "-"))

# Proportion of each combination
combination_proportions <- summary(best_combinations) / length(best_combinations)*100

# Print the proportions
print(combination_proportions)

# 

################################################################################    Main model total population
write.csv(DtDr4, file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/DtDr4.csv", row.names=FALSE)

DtDr4 <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/DtDr4.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
unique(DtDr4$Extreme_Class_12m)
#test6 <- DtDr4[(DtDr4$Extreme_Class_6m=="Moderate2SevereD_Imp"),]

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)




mylist6 <- list()
n <-unique(DtDr4$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr4[(DtDr4$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  #gam.check(fit_gam1)
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county_fips <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Firearm"
  mylist6[[i]] <- p_table
}
FR6_Counties_tanom<- do.call("rbind",mylist6)



mylist12 <- list()
n <-unique(DtDr4$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr4[(DtDr4$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  #gam.check(fit_gam1)
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county_fips <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist12[[i]] <- p_table
}
FR12_Counties_tanom<- do.call("rbind",mylist12)



### nonfirearm
mylist6 <- list()
n <-unique(DtDr4$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr4[(DtDr4$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  #gam.check(fit_gam1)
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county_fips <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"NonFirearm"
  mylist6[[i]] <- p_table
}
NFR6_Counties_tanom<- do.call("rbind",mylist6)

mylist12 <- list()
n <-unique(DtDr4$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr4[(DtDr4$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  #gam.check(fit_gam1)
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county_fips <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"NonFirearm"
  mylist12[[i]] <- p_table
}
NFR12_Counties_tanom<- do.call("rbind",mylist12)

# changed the title to cutoff 50pc
coef_Counties_nb_jb_cdi50 <-rbind(FR6_Counties_tanom,FR12_Counties_tanom,NFR6_Counties_tanom,NFR12_Counties_tanom)
#write.csv(coef_Counties_nb_jb_cdi50, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/coef_Counties_US_ms_cdi50.csv")
#coef_Counties_nb_jb_cdi50<- read.csv("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/coef_Counties_US_ms_cdi50.csv")



names(coef_Counties_nb_jb_cdi50)[names(coef_Counties_nb_jb_cdi50) == "type"] <- "Type"

coef_Counties_nb_jb_cdi50$Extreme <- NA
coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_6mModerate2SevereD_Wrs", row.names(coef_Counties_nb_jb_cdi50))] <- "M2SDWrs"
coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_12mModerate2SevereD_Wrs", row.names(coef_Counties_nb_jb_cdi50))] <- "M2SDWrs"

coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_6mSevere2ExceptionalD_Imp", row.names(coef_Counties_nb_jb_cdi50))] <- "S2EDImp"
coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_12mSevere2ExceptionalD_Imp", row.names(coef_Counties_nb_jb_cdi50))] <- "S2EDImp"

coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_6mModerate2SevereD_Imp", row.names(coef_Counties_nb_jb_cdi50))] <- "M2SDImp"
coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_12mModerate2SevereD_Imp", row.names(coef_Counties_nb_jb_cdi50))] <- "M2SDImp"

coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_6mSevere2ExceptionalD_Wrs", row.names(coef_Counties_nb_jb_cdi50))] <- "S2EDWrs"
coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_12mSevere2ExceptionalD_Wrs", row.names(coef_Counties_nb_jb_cdi50))] <- "S2EDWrs"

coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_6mModerate2SevereW", row.names(coef_Counties_nb_jb_cdi50))] <- "wet"
coef_Counties_nb_jb_cdi50$Extreme[grep("^Extreme_Class_12mModerate2SevereW", row.names(coef_Counties_nb_jb_cdi50))] <- "wet"

unique(coef_Counties_nb_jb_cdi50$Extreme)
coef_Counties_nb_jb_cdi50 <- coef_Counties_nb_jb_cdi50 %>%
  filter(!is.na(Extreme))

summary(coef_Counties_nb_jb_cdi50)


############################################################################################################################################.   12-month

shapefile_path <- "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/cb_2018_us_county_5m/cb_2018_us_county_5m.shp"
county_shapefile <- read_sf(shapefile_path)
conus_shapefile <- county_shapefile[which(county_shapefile$STATEFP %in% c("01", "04", "05", "06", "08", "09", "10", "11", "12", "13", "16", "17", "18", "19", "20", "21", "22", "23", "24", "25", "26", "27", "28", "29", "30", "31", "32", "33", "34", "35", "36", "37", "38", "39", "40", "41", "42", "44", "45", "46", "47", "48", "49", "50", "51", "53", "54", "55", "56")), ]
conus_shapefile$GEOID <- as.numeric(conus_shapefile$GEOID)


test1 <- coef_Counties_nb_jb_cdi50[(coef_Counties_nb_jb_cdi50$Type=="Firearm" & coef_Counties_nb_jb_cdi50$Extreme=="M2SDImp" & coef_Counties_nb_jb_cdi50$Duration==12),]
ntot <- nrow(test1)
n <- nrow(test1[test1$Std..Error>2,])
test2 <- test1[!(test1$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test2)
A1<- coef(summary(M2SDImp_fr))
A1$Extreme <- "M2SDImp"
A1$Type <-"Firearm"
A1$Duration<-12
A1$nrm <- n
A1$ntot <- ntot
A1$IRR <- exp(A1$estimate)
A1$IRR_L <- exp(A1$ci.lb)
A1$IRR_U <- exp(A1$ci.ub)
A1$prcnt <- (A1$nrm/A1$ntot)*100
A1$certainty <- ifelse(A1$prcnt <15, 'High', 'Low')
test1Inc <- test1[!(test1$Std..Error>2),]
test1Exc <- test1[(test1$Std..Error>2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDImp_12.jpg", width = 8, height = 6, dpi = 300)


n <- nrow(test1[test1$Population<25000,])
test2 <- test1[!(test1$Population<25000),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test2)
B1<- coef(summary(M2SDImp_fr))
B1$Extreme <- "M2SDImp"
B1$Type <-"Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Incpop25 <- test1[(test1$Population>25000),]
test1Excpop25 <- test1[(test1$Population<25000),]
IncCounties <- unique(test1Incpop25$county_fips)
ExcCounties <- unique(test1Excpop25$county_fips)
merged_dataInc <- merge(conus_shapefile, test1Incpop25, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Excpop25, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDImp_12.jpg", width = 8, height = 6, dpi = 300)


n <- nrow(test1[test1$Population<10000,])
test2 <- test1[!(test1$Population<10000),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test2)
C1<- coef(summary(M2SDImp_fr))
C1$Extreme <- "M2SDImp"
C1$Type <-"Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Incpop10 <- test1[!(test1$Population>10000),]
test1Excpop10 <- test1[(test1$Population<10000),]
IncCounties <- unique(test1Incpop10$county_fips)
ExcCounties <- unique(test1Excpop10$county_fips)
merged_dataInc <- merge(conus_shapefile, test1Incpop10, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Excpop10, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDImp_12.jpg", width = 8, height = 6, dpi = 300)


n <- nrow(test1[test1$Population<30000,])
test2 <- test1[!(test1$Population<30000),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test2)
D1<- coef(summary(M2SDImp_fr))
D1$Extreme <- "M2SDImp"
D1$Type <-"Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Incpop30 <- test1[!(test1$Population>30000),]
test1Excpop30 <- test1[(test1$SPopulation<30000),]
IncCounties <- unique(test1Incpop30$county_fips)
ExcCounties <- unique(test1Excpop30$county_fips)
merged_dataInc <- merge(conus_shapefile, test1Incpop30, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Excpop30, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDImp_12.jpg", width = 8, height = 6, dpi = 300)


A1$MetaCr <- "SE>2"
B1$MetaCr <- "25000"
C1$MetaCr <- "10000"
D1$MetaCr <- "30000"

print(A1)
print(C1)
print(B1)
print(D1)



#########################################

test1 <- coef_Counties_nb_jb_cdi50[(coef_Counties_nb_jb_cdi50$Type=="Firearm" & coef_Counties_nb_jb_cdi50$Extreme=="M2SDWrs" & coef_Counties_nb_jb_cdi50$Duration==12),]
ntot <- nrow(test1)
n <- nrow(test1[test1$Std..Error>2,])
test2 <- test1[!(test1$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test2)
A2<- coef(summary(M2SDImp_fr))
A2$Extreme <- "M2SDWrs"
A2$Type <-"Firearm"
A2$Duration<-12
A2$nrm <- n
A2$ntot <- ntot
A2$IRR <- exp(A2$estimate)
A2$IRR_L <- exp(A2$ci.lb)
A2$IRR_U <- exp(A2$ci.ub)
A2$prcnt <- (A2$nrm/A2$ntot)*100
A2$certainty <- ifelse(A2$prcnt <15, 'High', 'Low')
test1Inc <- test1[!(test1$Std..Error>2),]
test1Exc <- test1[(test1$Std..Error>2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCounties <- unique(test1Exc$county_fips)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/F_M2SDWrs_12.jpg", width = 8, height = 6, dpi = 300)





n <- nrow(test1[test1$Population<25000,])
test2 <- test1[!(test1$Population<25000),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test2)
B2<- coef(summary(M2SDImp_fr))
B2$Extreme <- "M2SDWrs"
B2$Type <-"Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Incpop25 <- test1[(test1$Population>25000),]
test1Excpop25 <- test1[(test1$Population<25000),]
IncCounties <- unique(test1Incpop25$county_fips)
ExcCounties <- unique(test1Excpop25$county_fips)
merged_dataInc <- merge(conus_shapefile, test1Incpop25, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Excpop25, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDWrs_12.jpg", width = 8, height = 6, dpi = 300)


n <- nrow(test1[test1$Population<10000,])
test2 <- test1[!(test1$Population<10000),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test2)
C2<- coef(summary(M2SDImp_fr))
C2$Extreme <- "M2SDWrs"
C2$Type <-"Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Incpop10 <- test1[!(test1$Population>10000),]
test1Excpop10 <- test1[(test1$Population<10000),]
IncCounties <- unique(test1Incpop10$county_fips)
ExcCounties <- unique(test1Excpop10$county_fips)
merged_dataInc <- merge(conus_shapefile, test1Incpop10, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Excpop10, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDWrs_12.jpg", width = 8, height = 6, dpi = 300)


n <- nrow(test1[test1$Population<30000,])
test2 <- test1[!(test1$Population<30000),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test2)
D2<- coef(summary(M2SDImp_fr))
D2$Extreme <- "M2SDWrs"
D2$Type <-"Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Incpop30 <- test1[!(test1$Population>30000),]
test1Excpop30 <- test1[(test1$SPopulation<30000),]
IncCounties <- unique(test1Incpop30$county_fips)
ExcCounties <- unique(test1Excpop30$county_fips)
merged_dataInc <- merge(conus_shapefile, test1Incpop30, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Excpop30, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDWrs_12.jpg", width = 8, height = 6, dpi = 300)

# 
A2$MetaCr <- "SE>2"
B2$MetaCr <- "25000"
C2$MetaCr <- "10000"
D2$MetaCr <- "30000"

print(A2)
print(C2)
print(B2)
print(D2)



# Filter data for SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[(coef_Counties_nb_jb_cdi50$Type == "Firearm" & 
                                      coef_Counties_nb_jb_cdi50$Extreme == "S2EDWrs" & 
                                      coef_Counties_nb_jb_cdi50$Duration == 12),]
ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded based on SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep counties with SE ≤ 2

# Run meta-analysis
S2EDWrs_fr <- rma(Estimate, sei = Std..Error, data = test2)
A3 <- coef(summary(S2EDWrs_fr))

# Annotate results
A3$Extreme <- "S2EDWrs"
A3$Type <- "Firearm"
A3$Duration <- 12
A3$nrm <- n  # number removed
A3$ntot <- ntot
A3$IRR <- exp(A3$estimate)
A3$IRR_L <- exp(A3$ci.lb)
A3$IRR_U <- exp(A3$ci.ub)
A3$prcnt <- (A3$nrm / A3$ntot) * 100
A3$certainty <- ifelse(A3$prcnt < 15, 'High', 'Low')

# Split into included and excluded for plotting
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCounties <- unique(test1Exc$county_fips)

# Merge with shapefile
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Plot excluded counties
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save plot
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/F_S2EDWrs_12_SE.jpg", width = 8, height = 6, dpi = 300)
A3$MetaCr <- "SE>2"




# Filter data for SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[(coef_Counties_nb_jb_cdi50$Type == "Firearm" & 
                                      coef_Counties_nb_jb_cdi50$Extreme == "S2EDImp" & 
                                      coef_Counties_nb_jb_cdi50$Duration == 12),]
ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded based on SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep counties with SE ≤ 2

# Run meta-analysis
S2EDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
A4 <- coef(summary(S2EDImp_fr))

# Annotate results
A4$Extreme <- "S2EDImp"
A4$Type <- "Firearm"
A4$Duration <- 12
A4$nrm <- n  # number removed
A4$ntot <- ntot
A4$IRR <- exp(A4$estimate)
A4$IRR_L <- exp(A4$ci.lb)
A4$IRR_U <- exp(A4$ci.ub)
A4$prcnt <- (A4$nrm / A4$ntot) * 100
A4$certainty <- ifelse(A4$prcnt < 15, 'High', 'Low')

# Split into included and excluded for plotting
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCounties <- unique(test1Exc$county_fips)

# Merge with shapefile
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Plot excluded counties
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save plot
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/F_S2EDImp_12_SE.jpg", width = 8, height = 6, dpi = 300)

A4$MetaCr <- "SE>2"



# NON-Firearm with SE ≤ 2 criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "NonFirearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "M2SDImp" & 
    coef_Counties_nb_jb_cdi50$Duration == 12,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded with SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Retain SE ≤ 2

# Meta-analysis
M2SDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
A5 <- coef(summary(M2SDImp_fr))

# Annotate results
A5$Extreme <- "M2SDImp"
A5$Type <- "NonFirearm"
A5$Duration <- 12
A5$nrm <- n
A5$ntot <- ntot
A5$IRR <- exp(A5$estimate)
A5$IRR_L <- exp(A5$ci.lb)
A5$IRR_U <- exp(A5$ci.ub)
A5$prcnt <- (A5$nrm / A5$ntot) * 100
A5$certainty <- ifelse(A5$prcnt < 15, 'High', 'Low')
A5$MetaCr <- "SE≤2"

# County-level maps
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCounties <- unique(test1Exc$county_fips)

merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Plot excluded counties
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NF_M2SDImp_12_SE.jpg", 
       width = 8, height = 6, dpi = 300)
A5$MetaCr <- "SE>2"


# NON-Firearm with SE ≤ 2 criterion for M2SDWrs
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "NonFirearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "M2SDWrs" & 
    coef_Counties_nb_jb_cdi50$Duration == 12,]

ntot <- nrow(test1)  # Total counties
n <- nrow(test1[test1$Std..Error > 2,])  # Excluded with SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Included

# Run meta-analysis
M2SDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
A6 <- coef(summary(M2SDImp_fr))

# Annotate results
A6$Extreme <- "M2SDWrs"
A6$Type <- "NonFirearm"
A6$Duration <- 12
A6$nrm <- n
A6$ntot <- ntot
A6$IRR <- exp(A6$estimate)
A6$IRR_L <- exp(A6$ci.lb)
A6$IRR_U <- exp(A6$ci.ub)
A6$prcnt <- (A6$nrm / A6$ntot) * 100
A6$certainty <- ifelse(A6$prcnt < 15, 'High', 'Low')
A6$MetaCr <- "SE≤2"

# Identify included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCounties <- unique(test1Exc$county_fips)

# Merge for spatial plotting
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Plot counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save map
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NF_M2SDWrs_12_SE.jpg", 
       width = 8, height = 6, dpi = 300)
A6$MetaCr <- "SE>2"



# NON-Firearm with SE ≤ 2 criterion for S2EDWrs
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "NonFirearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "S2EDWrs" & 
    coef_Counties_nb_jb_cdi50$Duration == 12,]

ntot <- nrow(test1)  # Total counties
n <- nrow(test1[test1$Std..Error > 2,])  # Excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Included counties only

# Run meta-analysis
M2SDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
A7 <- coef(summary(M2SDImp_fr))

# Annotate results
A7$Extreme <- "S2EDWrs"
A7$Type <- "NonFirearm"
A7$Duration <- 12
A7$nrm <- n
A7$ntot <- ntot
A7$IRR <- exp(A7$estimate)
A7$IRR_L <- exp(A7$ci.lb)
A7$IRR_U <- exp(A7$ci.ub)
A7$prcnt <- (A7$nrm / A7$ntot) * 100
A7$certainty <- ifelse(A7$prcnt < 15, 'High', 'Low')
A7$MetaCr <- "SE≤2"

# Identify included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCounties <- unique(test1Exc$county_fips)

# Merge for spatial mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Plot counties excluded under SE > 2 criterion
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save plot
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NF_S2EDWrs_12_SE.jpg", 
       width = 8, height = 6, dpi = 300)
A7$MetaCr <- "SE>2"


test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "NonFirearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "S2EDImp" & 
    coef_Counties_nb_jb_cdi50$Duration == 12,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Excluded due to high SE
test2 <- test1[!(test1$Std..Error > 2),]  # Filtered dataset

# Meta-analysis
M2SDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
A8 <- coef(summary(M2SDImp_fr))

# Annotate results
A8$Extreme <- "S2EDImp"
A8$Type <- "NonFirearm"
A8$Duration <- 12
A8$nrm <- n
A8$ntot <- ntot
A8$IRR <- exp(A8$estimate)
A8$IRR_L <- exp(A8$ci.lb)
A8$IRR_U <- exp(A8$ci.ub)
A8$prcnt <- (A8$nrm / A8$ntot) * 100
A8$certainty <- ifelse(A8$prcnt < 15, 'High', 'Low')
A8$MetaCr <- "SE≤2"

# Split data
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCounties <- unique(test1Exc$county_fips)

# Merge for spatial mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Plot
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NF_S2EDImp_12_SE.jpg", 
       width = 8, height = 6, dpi = 300)
A8$MetaCr <- "SE>2"

meta_US_12<-rbind(A1,A2,A3,A4,A5,A6,A7,A8)

write.csv(meta_US_12,"/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/meta_US_50pc_12.csv")


########################################################### End of Mapping excluded and included counties for non-firearm S2EDWrs for 6-month as it has 157 counties removed.


# Firearm suicide, M2SDImp, 6-month duration, SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "Firearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "M2SDImp" & 
    coef_Counties_nb_jb_cdi50$Duration == 6,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep only SE ≤ 2

# Meta-analysis
M2SDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
B1 <- coef(summary(M2SDImp_fr))

# Annotate meta-analysis result
B1$Extreme <- "M2SDImp"
B1$Type <- "Firearm"
B1$Duration <- 6
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$prcnt <- (B1$nrm / B1$ntot) * 100
B1$certainty <- ifelse(B1$prcnt < 15, 'High', 'Low')
B1$MetaCr <- "SE≤2"

# Extract included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)

# Merge for mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Map counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save the figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDImp_6_SE.jpg", 
       width = 8, height = 6, dpi = 300)


# Firearm suicide, M2SDWrs, 6-month duration, SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "Firearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "M2SDWrs" & 
    coef_Counties_nb_jb_cdi50$Duration == 6,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep only SE ≤ 2

# Meta-analysis
M2SDWrs_fr <- rma(Estimate, sei = Std..Error, data = test2)
B2 <- coef(summary(M2SDWrs_fr))

# Annotate meta-analysis result
B2$Extreme <- "M2SDWrs"
B2$Type <- "Firearm"
B2$Duration <- 6
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$prcnt <- (B2$nrm / B2$ntot) * 100
B2$certainty <- ifelse(B2$prcnt < 15, 'High', 'Low')
B2$MetaCr <- "SE≤2"

# Extract included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)

# Merge for mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Map counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save the figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_M2SDWrs_6_SE.jpg", 
       width = 8, height = 6, dpi = 300)





# Firearm suicide, S2EDWrs, 6-month duration, SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "Firearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "S2EDWrs" & 
    coef_Counties_nb_jb_cdi50$Duration == 6,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep only SE ≤ 2

# Meta-analysis
S2EDWrs_fr <- rma(Estimate, sei = Std..Error, data = test2)
B3 <- coef(summary(S2EDWrs_fr))

# Annotate meta-analysis result
B3$Extreme <- "S2EDWrs"
B3$Type <- "Firearm"
B3$Duration <- 6
B3$nrm <- n
B3$ntot <- ntot
B3$IRR <- exp(B3$estimate)
B3$IRR_L <- exp(B3$ci.lb)
B3$IRR_U <- exp(B3$ci.ub)
B3$prcnt <- (B3$nrm / B3$ntot) * 100
B3$certainty <- ifelse(B3$prcnt < 15, 'High', 'Low')
B3$MetaCr <- "SE≤2"

# Extract included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)

# Merge for mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Map counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save the figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_S2EDWrs_6_SE.jpg", 
       width = 8, height = 6, dpi = 300)





# Firearm suicide, S2EDImp, 6-month duration, SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "Firearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "S2EDImp" & 
    coef_Counties_nb_jb_cdi50$Duration == 6,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep only SE ≤ 2

# Meta-analysis
S2EDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
B4 <- coef(summary(S2EDImp_fr))

# Annotate meta-analysis result
B4$Extreme <- "S2EDImp"
B4$Type <- "Firearm"
B4$Duration <- 6
B4$nrm <- n
B4$ntot <- ntot
B4$IRR <- exp(B4$estimate)
B4$IRR_L <- exp(B4$ci.lb)
B4$IRR_U <- exp(B4$ci.ub)
B4$prcnt <- (B4$nrm / B4$ntot) * 100
B4$certainty <- ifelse(B4$prcnt < 15, 'High', 'Low')
B4$MetaCr <- "SE≤2"

# Extract included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)

# Merge for mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Map counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save the figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Aug_F_S2EDImp_6_SE.jpg", 
       width = 8, height = 6, dpi = 300)




# Non-Firearm suicide, M2SDImp, 6-month duration, SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "NonFirearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "M2SDImp" & 
    coef_Counties_nb_jb_cdi50$Duration == 6,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep only SE ≤ 2

# Meta-analysis
M2SDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
B5 <- coef(summary(M2SDImp_fr))

# Annotate meta-analysis result
B5$Extreme <- "M2SDImp"
B5$Type <- "NonFirearm"
B5$Duration <- 6
B5$nrm <- n
B5$ntot <- ntot
B5$IRR <- exp(B5$estimate)
B5$IRR_L <- exp(B5$ci.lb)
B5$IRR_U <- exp(B5$ci.ub)
B5$prcnt <- (B5$nrm / B5$ntot) * 100
B5$certainty <- ifelse(B5$prcnt < 15, 'High', 'Low')
B5$MetaCr <- "SE≤2"

# Extract included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)

# Merge for mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Map counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save the figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NF_M2SDImp_6_SE.jpg", 
       width = 8, height = 6, dpi = 300)



# Non-Firearm suicide, M2SDWrs, 6-month duration, SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "NonFirearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "M2SDWrs" & 
    coef_Counties_nb_jb_cdi50$Duration == 6,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep only SE ≤ 2

# Meta-analysis
M2SDWrs_fr <- rma(Estimate, sei = Std..Error, data = test2)
B6 <- coef(summary(M2SDWrs_fr))

# Annotate meta-analysis result
B6$Extreme <- "M2SDWrs"
B6$Type <- "NonFirearm"
B6$Duration <- 6
B6$nrm <- n
B6$ntot <- ntot
B6$IRR <- exp(B6$estimate)
B6$IRR_L <- exp(B6$ci.lb)
B6$IRR_U <- exp(B6$ci.ub)
B6$prcnt <- (B6$nrm / B6$ntot) * 100
B6$certainty <- ifelse(B6$prcnt < 15, 'High', 'Low')
B6$MetaCr <- "SE≤2"

# Extract included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)

# Merge for mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Map counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save the figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NF_M2SDWrs_6_SE.jpg", 
       width = 8, height = 6, dpi = 300)




# Non-Firearm suicide, S2EDWrs, 6-month duration, SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "NonFirearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "S2EDWrs" & 
    coef_Counties_nb_jb_cdi50$Duration == 6,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep only SE ≤ 2

# Meta-analysis
S2EDWrs_fr <- rma(Estimate, sei = Std..Error, data = test2)
B7 <- coef(summary(S2EDWrs_fr))

# Annotate meta-analysis result
B7$Extreme <- "S2EDWrs"
B7$Type <- "NonFirearm"
B7$Duration <- 6
B7$nrm <- n
B7$ntot <- ntot
B7$IRR <- exp(B7$estimate)
B7$IRR_L <- exp(B7$ci.lb)
B7$IRR_U <- exp(B7$ci.ub)
B7$prcnt <- (B7$nrm / B7$ntot) * 100
B7$certainty <- ifelse(B7$prcnt < 15, 'High', 'Low')
B7$MetaCr <- "SE≤2"

# Extract included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)

# Merge for mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Map counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save the figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NF_S2EDWrs_6_SE.jpg", 
       width = 8, height = 6, dpi = 300)



# Non-Firearm suicide, S2EDImp, 6-month duration, SE ≤ 2 inclusion criterion
test1 <- coef_Counties_nb_jb_cdi50[
  coef_Counties_nb_jb_cdi50$Type == "NonFirearm" & 
    coef_Counties_nb_jb_cdi50$Extreme == "S2EDImp" & 
    coef_Counties_nb_jb_cdi50$Duration == 6,]

ntot <- nrow(test1)  # Total number of counties
n <- nrow(test1[test1$Std..Error > 2,])  # Number excluded due to SE > 2
test2 <- test1[!(test1$Std..Error > 2),]  # Keep only SE ≤ 2

# Meta-analysis
S2EDImp_fr <- rma(Estimate, sei = Std..Error, data = test2)
B8 <- coef(summary(S2EDImp_fr))

# Annotate meta-analysis result
B8$Extreme <- "S2EDImp"
B8$Type <- "NonFirearm"
B8$Duration <- 6
B8$nrm <- n
B8$ntot <- ntot
B8$IRR <- exp(B8$estimate)
B8$IRR_L <- exp(B8$ci.lb)
B8$IRR_U <- exp(B8$ci.ub)
B8$prcnt <- (B8$nrm / B8$ntot) * 100
B8$certainty <- ifelse(B8$prcnt < 15, 'High', 'Low')
B8$MetaCr <- "SE≤2"

# Extract included and excluded counties
test1Inc <- test1[!(test1$Std..Error > 2),]
test1Exc <- test1[(test1$Std..Error > 2),]
IncCounties <- unique(test1Inc$county_fips)
ExcCountiesSE <- unique(test1Exc$county_fips)

# Merge for mapping
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county_fips", all.y = TRUE)

# Map counties excluded due to SE > 2
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")

# Save the figure
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/NF_S2EDImp_6_SE.jpg", 
       width = 8, height = 6, dpi = 300)


meta_US_6<-rbind(B1,B2,B3,B4,B5,B6,B7,B8)

write.csv(meta_US_6,"/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/meta_US_50pc_6.csv")



## Read DtDr4 again
################################## calculating population for the table 1 #######################################

Suicide_extreme <- aggregate(x = DtDr4[c("Firearm_Suicide","Non_Firearm_Suicide","Population")],
                             FUN = sum,
                             by = list(DtDr4$Extreme_Class_12m))
total_firearm_suicides <- sum(Suicide_extreme$Firearm_Suicide)

# Add a new column for firearm suicide percentage
Suicide_extreme <- Suicide_extreme %>%
  mutate(Firearm_Suicide_Percentage = round((Firearm_Suicide / total_firearm_suicides) * 100, 2))

total_nfirearm_suicides <- sum(Suicide_extreme$Non_Firearm_Suicide)

# Add a new column for firearm suicide percentage
Suicide_extreme <- Suicide_extreme %>%
  mutate(nFirearm_Suicide_Percentage = round((Non_Firearm_Suicide / total_nfirearm_suicides) * 100, 2))
write.csv(Suicide_extreme,"/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Suicide_extreme.csv")



meta_us_12 <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/meta_US_50pc_12.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)

write.csv(meta_us_12,"/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/meta_us_12_md.csv")

meta_us_12_md <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/meta_us_12_md.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
meta_us_12_md$group2 <- paste(meta_us_12_md$Extreme, meta_us_12_md$Duration, sep = "")
unique(meta_us_12_md$group2)
meta_us_12_md$Duration <- as.character(meta_us_12_md$Duration)
meta_us_12_md$group2 <- factor(meta_us_12_md$group2,      # Reordering group factor levels
                               levels = c("M2SDWrs1","S2EDWrs1","S2EDImp1","M2SDImp1","M2SDWrs6","S2EDWrs6","S2EDImp6","M2SDImp6","M2SDWrs12","S2EDWrs12","S2EDImp12","M2SDImp12"))
meta_us_12_md$Type <- factor(meta_us_12_md$Type,      # Reordering group factor levels
                             levels = c("Firearm","NonFirearm"))
colnames(meta_us_12_md)[9]<- "Drought_Severity"
meta_us_12_md$Drought_Severity[meta_us_12_md$Drought_Severity=="M2SDImp"]<-"Improving M2SD"
meta_us_12_md$Drought_Severity[meta_us_12_md$Drought_Severity=="S2EDImp"]<-"Improving S2ED"
meta_us_12_md$Drought_Severity[meta_us_12_md$Drought_Severity=="M2SDWrs"]<-"Worsening M2SD"
meta_us_12_md$Drought_Severity[meta_us_12_md$Drought_Severity=="S2EDWrs"]<-"Worsening S2ED"
meta_us_12_md$Drought_Severity <- factor(meta_us_12_md$Drought_Severity,      # Reordering group factor levels
                                         levels = c("Worsening M2SD", "Worsening S2ED","Improving S2ED","Improving M2SD"))

pd <- position_dodge(0.9)

P <- meta_us_12_md %>%
  mutate(Duration = fct_relevel(Duration, "12")) %>%
  ggplot(aes(x = Type, y = IRR, shape = Drought_Severity, group = group2)) +
  geom_errorbar(aes(ymin = IRR_L, ymax = IRR_U), colour = "black", width = 0.5, position = pd, size = 1.2) + 
  geom_point(position = pd, size = 10) +  # Increase the size of the symbols
  scale_shape_manual(values = c(16, 15, 17, 18)) +
  labs(shape = "Drought Severity") +
  theme_bw() +
  theme(
    axis.text.x = element_text(size = 20, face = "bold"),
    axis.text.y = element_text(size = 20),
    axis.title = element_text(size = 18, face = "bold"),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 18, face = "bold"),
    legend.key.size = unit(1, "cm")
  )

P2 <- P + 
  geom_hline(aes(yintercept = 1.0), linetype = "dashed", color = "red", size = 2) +
  theme(
    strip.text = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 16, face = "bold"),
    legend.position = c(0.9, 0.74),
    axis.title.x = element_blank()
  )

p3 <- P2 + labs(y = "Incidence Rate Ratio (IRR)")
# Increase font size for the x-axis labels and y-axis labels, and bolden the x-axis and y-axis labels
p3 <- p3 + theme(axis.text.x = element_text(size = 24, face = "bold"), axis.text.y = element_text(size = 24))
# Increase the size of the symbols
p3 <- p3 + guides(shape = guide_legend(override.aes = list(size = 8)))
# Increase the font size for the facet grid panels
p3 <- p3 + theme(strip.text = element_text(size = 20))
# Increase the font size and bolden the legend text
p3 <- p3 + theme(legend.text = element_text(size = 16, face = "bold"))
p3

ggsave(filename ="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Meta_US_IRR.png",plot = p3)





# Drought frequency calculation

DtDr4$count<- 1

Dr_frq <- aggregate(x = DtDr4[c("count")],
                    FUN = sum,
                    by = list(DtDr4$Extreme_Class_12m))
total_months <- sum(Dr_frq$count)
Dr_frq <- Dr_frq %>%
  mutate(event_percentage = round((count / total_months) * 100, 2))
write.csv(Dr_frq, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Dr_frq.csv")


#Age
Dtn1 <- Dtn %>%
  filter(AgeGr != 1)

Dtn1 <- Dtn1 %>%
  mutate(
    AgeGr = case_when(
      AgeGr %in% c(2, 3) ~ 1,
      AgeGr == 4 ~ 2,
      TRUE ~ AgeGr
    )
  )


Dtn_agg_age <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$AgeGr))
colnames(Dtn_agg_age)<-c("Var","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")
Dtn_agg_age$Covariate<- "Age"
total_fr <- sum(Dtn_agg_age$Firearm_Suicide)
total_nfr <- sum(Dtn_agg_age$Non_Firearm_Suicide)
Dtn_agg_age <- Dtn_agg_age %>%
  mutate(fr_percentage = round((Firearm_Suicide / total_fr) * 100, 2))
Dtn_agg_age <- Dtn_agg_age %>%
  mutate(nfr_percentage = round((Non_Firearm_Suicide / total_nfr) * 100, 2))



# Recode Race groups as per your requirement
Dtn2 <- Dtn1 %>%
  mutate(
    Race = case_when(
      Race %in% c(2,3) ~ 2,
      Race == 1 ~ 1,
      TRUE ~ Race
    )
  )



#race
Dtn_agg_race<- aggregate(x = Dtn2[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn2$Race))
colnames(Dtn_agg_race)<-c("Var","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")
Dtn_agg_race$Covariate<- "Race"
total_fr <- sum(Dtn_agg_race$Firearm_Suicide)
total_nfr <- sum(Dtn_agg_race$Non_Firearm_Suicide)
Dtn_agg_race <- Dtn_agg_race %>%
  mutate(fr_percentage = round((Firearm_Suicide / total_fr) * 100, 2))
Dtn_agg_race <- Dtn_agg_race %>%
  mutate(nfr_percentage = round((Non_Firearm_Suicide / total_nfr) * 100, 2))


#sex
Dtn_agg_sex<- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                        FUN = sum,
                        by = list(Dtn1$Sex))
colnames(Dtn_agg_sex)<-c("Var","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")
Dtn_agg_sex$Covariate<- "Sex"
total_fr <- sum(Dtn_agg_sex$Firearm_Suicide)
total_nfr <- sum(Dtn_agg_sex$Non_Firearm_Suicide)
Dtn_agg_sex <- Dtn_agg_sex %>%
  mutate(fr_percentage = round((Firearm_Suicide / total_fr) * 100, 2))
Dtn_agg_sex <- Dtn_agg_sex %>%
  mutate(nfr_percentage = round((Non_Firearm_Suicide / total_nfr) * 100, 2))

#urban
Dtn_agg_urb<- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                        FUN = sum,
                        by = list(Dtn1$X2013.Binary))
colnames(Dtn_agg_urb)<-c("Var","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")
Dtn_agg_urb$Covariate<- "Urbanicity"
total_fr <- sum(Dtn_agg_urb$Firearm_Suicide)
total_nfr <- sum(Dtn_agg_urb$Non_Firearm_Suicide)
Dtn_agg_urb <- Dtn_agg_urb %>%
  mutate(fr_percentage = round((Firearm_Suicide / total_fr) * 100, 2))
Dtn_agg_urb <- Dtn_agg_urb %>%
  mutate(nfr_percentage = round((Non_Firearm_Suicide / total_nfr) * 100, 2))

suicide_count_sub <- rbind(Dtn_agg_age,Dtn_agg_race,Dtn_agg_sex,Dtn_agg_urb)
write.csv(suicide_count_sub,"/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/suicide_count_sub.csv")



Dtn1 <- Dtn %>%
  filter(AgeGr != 1)

# Recode age groups as per your requirement
Dtn1 <- Dtn1 %>%
  mutate(
    AgeGr = case_when(
      AgeGr %in% c(2, 3) ~ 1,
      AgeGr == 4 ~ 2,
      TRUE ~ AgeGr
    )
  )
summary(Dtn1)



Dtn_agg_age <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$AgeGr))
colnames(Dtn_agg_age)<-c("fips5d","State","Year","Month","AgeGr","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

summary(Dtn_agg_age)





eddi$Month <- as.integer(eddi$Month)
DtDr <- merge(Dtn_agg_age,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)

DtDr2 <- DtDr2[!(DtDr2$State=="HI" | DtDr2$State=="AK"),]
test <- DtDr2[is.na(DtDr2$eddi_01.usdm),]
summary(DtDr2)
L <-unique(DtDr2$fips5d)


DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

##############################################

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]

Tempn$month<-as.integer(Tempn$month)
Tempn$fips <- as.numeric(Tempn$fips)
Tempn <- Tempn[!(Tempn$year==1999),]

test1<- DtDr4[DtDr4$fips5d==51019,]
test2<- Tempn[Tempn$fips==51019,]
test3<- Dtn[Dtn$fips5d==51019,]

new_rows2 <- Tempn %>%
  filter(fips == 8013) %>%
  mutate(fips = 8014)
Tempn2 <- bind_rows(Tempn, new_rows2)
Tempn <- Tempn2

rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)


DtDr6 <- DtDr5[!is.na(DtDr5$AgeGr.x),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","Season","State.x","AgeGr.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "State.y" ,"cntfips","tmax","tmin","tmean","tmean_anomaly")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[5]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)


###################  county coef on age 
############################################################################################################  Main county Model

DtDr5 <- DtDr4[DtDr4$AgeGr.x==1,]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_age1_Counties<- do.call("rbind",mylist1)
#t_6m_age<-Tot_coef_6m_age1_Counties[(abs(Tot_coef_6m_age1_Counties$Estimate<2) & abs(Tot_coef_6m_age1_Counties$Std..Error<2)),]
f_6m_age<-Tot_coef_6m_age1_Counties


# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_age1_Counties<- do.call("rbind",mylist1)
f_12m_age<-Tot_coef_12m_age1_Counties

f_6m_age$Covariate <- "Age_1"
f_12m_age$Covariate <- "Age_1"
X1f <- rbind(f_6m_age,f_12m_age)
X1f$Group <-"Age"

#age 2
DtDr5 <- DtDr4[DtDr4$AgeGr.x==2,]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_age2_Counties<- do.call("rbind",mylist1)
f_6m_age<-Tot_coef_6m_age2_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_age2_Counties<- do.call("rbind",mylist1)
f_12m_age<-Tot_coef_12m_age2_Counties
f_6m_age$Covariate <- "Age_2"
f_12m_age$Covariate <- "Age_2"
X2f <- rbind(f_6m_age,f_12m_age)
X2f$Group <-"Age"


## race
# Recode Race groups as per your requirement
Dtn2 <- Dtn1 %>%
  mutate(
    Race = case_when(
      Race %in% c(2,3) ~ 2,
      Race == 1 ~ 1,
      TRUE ~ Race
    )
  )

#aggregate based on age
Dtn_agg_race <- aggregate(x = Dtn2[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                          FUN = sum,
                          by = list(Dtn2$fips5d,Dtn2$State.Abr.,Dtn2$Year,Dtn2$Month, Dtn2$Race))
colnames(Dtn_agg_race)

colnames(Dtn_agg_race)<-c("fips5d","State.x","Year","Month","Race","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_race,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
summary(DtDr)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]


DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Race.x),]
summary(DtDr6)


rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Race.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "cntfips","tmax","tmin","tmean","tmean_anomaly", "Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 

DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)

###################  county coef on race

############################################################################################################  Main county Model
DtDr5 <- DtDr4[DtDr4$Race.x==1,]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_race1_Counties<- do.call("rbind",mylist1)
#t_6m_age<-Tot_coef_6m_age1_Counties[(abs(Tot_coef_6m_age1_Counties$Estimate<2) & abs(Tot_coef_6m_age1_Counties$Std..Error<2)),]
f_6m_race<-Tot_coef_6m_race1_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_race1_Counties<- do.call("rbind",mylist1)
f_12m_race<-Tot_coef_12m_race1_Counties

f_6m_race$Covariate <- "Race_1"
f_12m_race$Covariate <- "Race_1"
X5f <- rbind(f_6m_race,f_12m_race)
X5f$Group <-"Race"

#race 2
DtDr5 <- DtDr4[DtDr4$Race.x==2,]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_race2_Counties<- do.call("rbind",mylist1)
f_6m_race<-Tot_coef_6m_race2_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_race2_Counties<- do.call("rbind",mylist1)
f_12m_race<-Tot_coef_12m_race2_Counties

f_6m_race$Covariate <- "Race_2"
f_12m_race$Covariate <- "Race_2"
X6f <- rbind(f_6m_race,f_12m_race)
X6f$Group <-"Race"


#aggregate based on sex
Dtn_agg_sex <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$Sex))
colnames(Dtn_agg_sex)<-c("fips5d","State.x","Year","Month","Sex","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_sex,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Sex.x),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Sex.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "State" ,"cntfips","tmax","tmin","tmean","tmean_anomaly","Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)

###################  county coef on sex

############################################################################################################  Main county Model
DtDr5 <- DtDr4[DtDr4$Sex.x=="M",]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_sexM_Counties<- do.call("rbind",mylist1)
#t_6m_age<-Tot_coef_6m_age1_Counties[(abs(Tot_coef_6m_age1_Counties$Estimate<2) & abs(Tot_coef_6m_age1_Counties$Std..Error<2)),]
f_6m_sex<-Tot_coef_6m_sexM_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_sexM_Counties<- do.call("rbind",mylist1)
f_12m_sex<-Tot_coef_12m_sexM_Counties

f_6m_sex$Covariate <- "Sex_M"
f_12m_sex$Covariate <- "Sex_M"
X8f <- rbind(f_6m_sex,f_12m_sex)
X8f$Group <-"Sex"

#sex F
DtDr5 <- DtDr4[DtDr4$Sex.x=="F",]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_sexF_Counties<- do.call("rbind",mylist1)
f_6m_sex<-Tot_coef_6m_sexF_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_sexF_Counties<- do.call("rbind",mylist1)
f_12m_sex<-Tot_coef_12m_sexF_Counties
f_6m_sex$Covariate <- "Sex_F"
f_12m_sex$Covariate <- "Sex_F"
X9f <- rbind(f_6m_sex,f_12m_sex)
X9f$Group <-"Sex"


#################################################################### 
#################################################################### STRATIFICATION URBANICITY
#################################################################### 
summary(Dtn1)
#aggregate based on age
Dtn_agg_urb <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$X2013.Binary))

colnames(Dtn_agg_urb)<-c("fips5d","State.x","Year","Month","Urbanicity","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_urb,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]


DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Total_Suicide),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Urbanicity","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "cntfips","tmax","tmin","tmean","tmean_anomaly","Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)

###################  county coef on race

############################################################################################################  Main county Model
DtDr5 <- DtDr4[DtDr4$Urbanicity=="nonmetro",]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_urbN_Counties<- do.call("rbind",mylist1)
#t_6m_age<-Tot_coef_6m_age1_Counties[(abs(Tot_coef_6m_age1_Counties$Estimate<2) & abs(Tot_coef_6m_age1_Counties$Std..Error<2)),]
f_6m_urb<-Tot_coef_6m_urbN_Counties


# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_urbN_Counties<- do.call("rbind",mylist1)
f_12m_urb<-Tot_coef_12m_urbN_Counties

f_6m_urb$Covariate <- "urb_nonmetro"
f_12m_urb$Covariate <- "urb_nonmetro"
X10f <- rbind(f_6m_urb,f_12m_urb)
X10f$Group <-"Urbanicity"

#sex F
DtDr5 <- DtDr4[DtDr4$Urbanicity=="metro",]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for (i in 1:length(n)) {
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d == n[i]),]
  gam_formula6 <- as.formula(sprintf("Firearm_Suicide ~ Extreme_Class_6m + Season + s(tmean, k = 4) + s(time, k = 4) + offset(log(Population))"))
  
  fit_gam6 <- tryCatch(
    {
      gam(gam_formula6, family = nb(link = "log"), data = DtDrtst_6)
    },
    warning = function(w) {
      # Handle the warning message, for example:
      print(paste("Warning in iteration", i, ":", w$message))
      return(NULL)  # Return NULL to skip the current iteration and continue the loop
    },
    error = function(e) {
      # Handle the error, if needed
      print(paste("Error in iteration", i, ":", e$message))
      return(NULL)  # Return NULL to skip the current iteration and continue the loop
    }
  )
  
  if (!is.null(fit_gam6)) {
    sum_model6 <- summary(fit_gam6)
    p_table <- data.frame(sum_model6$p.table)
    p_table$county <- n[i]
    p_table$Population <- DtDrtst_6$Population[1]
    p_table$IRR <- exp(p_table$Estimate)
    p_table$Duration <- 6
    p_table$Statefips <- DtDrtst_6$Statefips[1]
    p_table$State <- DtDrtst_6$State[1]
    p_table$CR <- DtDrtst_6$CR[1]
    p_table$CR_lb <- DtDrtst_6$CR_lb[1]
    p_table$n <- nrow(DtDrtst_6)
    p_table$type <- "Firearm"
    mylist1[[i]] <- p_table
  }
  
  print(i)
}

Tot_coef_6m_urbM_Counties <- do.call("rbind", mylist1)
f_6m_urb <- Tot_coef_6m_urbM_Counties



# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_urbM_Counties<- do.call("rbind",mylist1)
f_12m_urb<-Tot_coef_12m_urbM_Counties
f_6m_urb$Covariate <- "urb_metro"
f_12m_urb$Covariate <- "urb_metro"
X11f <- rbind(f_6m_urb,f_12m_urb)
X11f$Group <-"Urbanicity"


write.csv(X1f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X1f.csv")
write.csv(X2f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X2f.csv")
#write.csv(X3f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X3f.csv")
#write.csv(X4f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X4f.csv")
write.csv(X5f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X5f.csv")
write.csv(X6f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X6f.csv")
#write.csv(X7f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X7f.csv")
write.csv(X8f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X8f.csv")
write.csv(X9f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X9f.csv")
write.csv(X10f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X10f.csv")
write.csv(X11f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X11f.csv")

#add and then delete
X1f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X1f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
X2f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X2f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
X5f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X5f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
X6f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X6f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
X8f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X8f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
X9f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X9f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
X10f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X10f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
X11f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/X11f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)




Xsf <- rbind(X1f,X2f,X5f,X6f,X8f,X9f,X10f,X11f)

write.csv(Xsf, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Xsf.csv")


Dtn1 <- Dtn %>%
  filter(AgeGr != 1)

# Recode age groups as per your requirement
Dtn1 <- Dtn1 %>%
  mutate(
    AgeGr = case_when(
      AgeGr %in% c(2, 3) ~ 1,
      AgeGr == 4 ~ 2,
      TRUE ~ AgeGr
    )
  )
summary(Dtn1)

Dtn_agg_age <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$AgeGr))
colnames(Dtn_agg_age)<-c("fips5d","State.x","Year","Month","AgeGr","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

summary(Dtn_agg_age)


DtDr <- merge(Dtn_agg_age,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]


DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

##############################################

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$AgeGr.x),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","Season","State.x","AgeGr.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "cntfips","tmax","tmin","tmean","tmean_anomaly")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[5]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)


###################  county coef on age 
############################################################################################################  Main county Model

DtDr5 <- DtDr4[DtDr4$AgeGr.x==1,]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_age1_Counties<- do.call("rbind",mylist1)
#t_6m_age<-Tot_coef_6m_age1_Counties[(abs(Tot_coef_6m_age1_Counties$Estimate<2) & abs(Tot_coef_6m_age1_Counties$Std..Error<2)),]
nf_6m_age<-Tot_coef_6m_age1_Counties


# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_age1_Counties<- do.call("rbind",mylist1)
nf_12m_age<-Tot_coef_12m_age1_Counties

nf_6m_age$Covariate <- "Age_1"
nf_12m_age$Covariate <- "Age_1"
nX1f <- rbind(nf_6m_age,nf_12m_age)
nX1f$Group <-"Age"

#age 2
DtDr5 <- DtDr4[DtDr4$AgeGr.x==2,]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_age2_Counties<- do.call("rbind",mylist1)
nf_6m_age<-Tot_coef_6m_age2_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_age2_Counties<- do.call("rbind",mylist1)
nf_12m_age<-Tot_coef_12m_age2_Counties
nf_6m_age$Covariate <- "Age_2"
nf_12m_age$Covariate <- "Age_2"
nX2f <- rbind(nf_6m_age,nf_12m_age)
nX2f$Group <-"Age"

## race
# Recode Race groups as per your requirement
Dtn2 <- Dtn1 %>%
  mutate(
    Race = case_when(
      Race %in% c(2,3) ~ 2,
      Race == 1 ~ 1,
      TRUE ~ Race
    )
  )



#aggregate based on age
Dtn_agg_race <- aggregate(x = Dtn2[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                          FUN = sum,
                          by = list(Dtn2$fips5d,Dtn2$State.Abr.,Dtn2$Year,Dtn2$Month, Dtn2$Race))
colnames(Dtn_agg_race)

colnames(Dtn_agg_race)<-c("fips5d","State.x","Year","Month","Race","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_race,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
summary(DtDr)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Race.x),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Race.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "cntfips","tmax","tmin","tmean","tmean_anomaly", "Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)

###################  county coef on race

############################################################################################################  Main county Model
DtDr5 <- DtDr4[DtDr4$Race.x==1,]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_race1_Counties<- do.call("rbind",mylist1)
#t_6m_age<-Tot_coef_6m_age1_Counties[(abs(Tot_coef_6m_age1_Counties$Estimate<2) & abs(Tot_coef_6m_age1_Counties$Std..Error<2)),]
nf_6m_race<-Tot_coef_6m_race1_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_race1_Counties<- do.call("rbind",mylist1)
nf_12m_race<-Tot_coef_12m_race1_Counties

nf_6m_race$Covariate <- "Race_1"
nf_12m_race$Covariate <- "Race_1"
nX5f <- rbind(nf_6m_race,nf_12m_race)
nX5f$Group <-"Race"

#race 2
DtDr5 <- DtDr4[DtDr4$Race.x==2,]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_race2_Counties<- do.call("rbind",mylist1)
nf_6m_race<-Tot_coef_6m_race2_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_race2_Counties<- do.call("rbind",mylist1)
nf_12m_race<-Tot_coef_12m_race2_Counties

nf_6m_race$Covariate <- "Race_2"
nf_12m_race$Covariate <- "Race_2"
nX6f <- rbind(nf_6m_race,nf_12m_race)
nX6f$Group <-"Race"

#aggregate based on sex
Dtn_agg_sex <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$Sex))

colnames(Dtn_agg_sex)<-c("fips5d","State.x","Year","Month","Sex","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_sex,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]
summary(DtDr2)



DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Sex.x),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Sex.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "cntfips","tmax","tmin","tmean","tmean_anomaly","Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)

###################  county coef on sex

############################################################################################################  Main county Model
DtDr5 <- DtDr4[DtDr4$Sex.x=="M",]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_sexM_Counties<- do.call("rbind",mylist1)
#t_6m_age<-Tot_coef_6m_age1_Counties[(abs(Tot_coef_6m_age1_Counties$Estimate<2) & abs(Tot_coef_6m_age1_Counties$Std..Error<2)),]
nf_6m_sex<-Tot_coef_6m_sexM_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_sexM_Counties<- do.call("rbind",mylist1)
nf_12m_sex<-Tot_coef_12m_sexM_Counties

nf_6m_sex$Covariate <- "Sex_M"
nf_12m_sex$Covariate <- "Sex_M"
nX8f <- rbind(nf_6m_sex,nf_12m_sex)
nX8f$Group <-"Sex"

#sex F
DtDr5 <- DtDr4[DtDr4$Sex.x=="F",]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_sexF_Counties<- do.call("rbind",mylist1)
nf_6m_sex<-Tot_coef_6m_sexF_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_sexF_Counties<- do.call("rbind",mylist1)
nf_12m_sex<-Tot_coef_12m_sexF_Counties
nf_6m_sex$Covariate <- "Sex_F"
nf_12m_sex$Covariate <- "Sex_F"
nX9f <- rbind(nf_6m_sex,nf_12m_sex)
nX9f$Group <-"Sex"


#################################################################### 
#################################################################### STRATIFICATION URBANICITY
#################################################################### 
summary(Dtn1)
#aggregate based on age
Dtn_agg_urb <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$X2013.Binary))

colnames(Dtn_agg_urb)<-c("fips5d","State.x","Year","Month","Urbanicity","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_urb,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Total_Suicide),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Urbanicity","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "cntfips","tmax","tmin","tmean","tmean_anomaly","Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)

###################  county coef on race

############################################################################################################  Main county Model
DtDr5 <- DtDr4[DtDr4$Urbanicity=="nonmetro",]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_6m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam6 <- gam(gam_formula6, family = nb(link="log"), data=DtDrtst_6))
  sum_model6<-summary(fit_gam6)
  p_table <- data.frame(sum_model6$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_6$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 6
  p_table$Statefips <- DtDrtst_6$Statefips[1]
  p_table$State <- DtDrtst_6$State[1]
  p_table$CR <- DtDrtst_6$CR[1]
  p_table$CR_lb <- DtDrtst_6$CR_lb[1]
  p_table$n <-nrow(DtDrtst_6)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_6m_urbN_Counties<- do.call("rbind",mylist1)
#t_6m_age<-Tot_coef_6m_age1_Counties[(abs(Tot_coef_6m_age1_Counties$Estimate<2) & abs(Tot_coef_6m_age1_Counties$Std..Error<2)),]
nf_6m_urb<-Tot_coef_6m_urbN_Counties

# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_urbN_Counties<- do.call("rbind",mylist1)
nf_12m_urb<-Tot_coef_12m_urbN_Counties

nf_6m_urb$Covariate <- "urb_nonmetro"
nf_12m_urb$Covariate <- "urb_nonmetro"
nX10f <- rbind(nf_6m_urb,nf_12m_urb)
nX10f$Group <-"Urbanicity"

DtDr5 <- DtDr4[DtDr4$Urbanicity=="metro",]
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for (i in 1:length(n)) {
  DtDrtst_6 <- DtDr5[(DtDr5$fips5d == n[i]),]
  gam_formula6 <- as.formula(sprintf("Non_Firearm_Suicide ~ Extreme_Class_6m + Season + s(tmean, k = 4) + s(time, k = 4) + offset(log(Population))"))
  
  fit_gam6 <- tryCatch(
    {
      gam(gam_formula6, family = nb(link = "log"), data = DtDrtst_6)
    },
    warning = function(w) {
      # Handle the warning message, for example:
      print(paste("Warning in iteration", i, ":", w$message))
      return(NULL)  # Return NULL to skip the current iteration and continue the loop
    },
    error = function(e) {
      # Handle the error, if needed
      print(paste("Error in iteration", i, ":", e$message))
      return(NULL)  # Return NULL to skip the current iteration and continue the loop
    }
  )
  
  if (!is.null(fit_gam6)) {
    sum_model6 <- summary(fit_gam6)
    p_table <- data.frame(sum_model6$p.table)
    p_table$county <- n[i]
    p_table$Population <- DtDrtst_6$Population[1]
    p_table$IRR <- exp(p_table$Estimate)
    p_table$Duration <- 6
    p_table$Statefips <- DtDrtst_6$Statefips[1]
    p_table$State <- DtDrtst_6$State[1]
    p_table$CR <- DtDrtst_6$CR[1]
    p_table$CR_lb <- DtDrtst_6$CR_lb[1]
    p_table$n <- nrow(DtDrtst_6)
    p_table$type <- "Non_Firearm"
    mylist1[[i]] <- p_table
  }
  
  print(i)
}

Tot_coef_6m_urbM_Counties <- do.call("rbind", mylist1)
nf_6m_urb <- Tot_coef_6m_urbM_Counties



# 12
mylist1 <- list()
n <-unique(DtDr5$fips5d)
length(n)
for(i in 1:length(n)){
  DtDrtst_12 <- DtDr5[(DtDr5$fips5d==n[i]),]
  gam_formula12 <- as.formula(sprintf("Non_Firearm_Suicide ~  Extreme_Class_12m +Season +s(tmean,k=4)+s(time, k=4)+offset(log(Population))"))
  try(fit_gam12 <- gam(gam_formula12, family = nb(link="log"), data=DtDrtst_12))
  sum_model12<-summary(fit_gam12)
  p_table <- data.frame(sum_model12$p.table)
  p_table$county <- n[i]
  p_table$Population <- DtDrtst_12$Population[1]
  p_table$IRR <- exp(p_table$Estimate)
  p_table$Duration <- 12
  p_table$Statefips <- DtDrtst_12$Statefips[1]
  p_table$State <- DtDrtst_12$State[1]
  p_table$CR <- DtDrtst_12$CR[1]
  p_table$CR_lb <- DtDrtst_12$CR_lb[1]
  p_table$n <-nrow(DtDrtst_12)
  print(i)
  p_table$type<-"Non_Firearm"
  mylist1[[i]] <- p_table
}
Tot_coef_12m_urbM_Counties<- do.call("rbind",mylist1)
nf_12m_urb<-Tot_coef_12m_urbM_Counties
nf_6m_urb$Covariate <- "urb_metro"
nf_12m_urb$Covariate <- "urb_metro"
nX11f <- rbind(nf_6m_urb,nf_12m_urb)
nX11f$Group <-"Urbanicity"


write.csv(nX1f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX1f.csv")
write.csv(nX2f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX2f.csv")
#write.csv(X3f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX3f.csv")
#write.csv(X4f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX4f.csv")
write.csv(nX5f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX5f.csv")
write.csv(nX6f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX6f.csv")
#write.csv(X7f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX7f.csv")
write.csv(nX8f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX8f.csv")
write.csv(nX9f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX9f.csv")
write.csv(nX10f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX10f.csv")
write.csv(nX11f, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX11f.csv")

#add and then delete
nX1f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX1f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
nX2f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX2f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
nX5f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX5f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
nX6f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX6f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
nX8f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX8f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
nX9f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX9f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
nX10f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX10f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
nX11f <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nX11f.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)




nXsf <- rbind(nX1f,nX2f,nX5f,nX6f,nX8f,nX9f,nX10f,nX11f)

write.csv(nXsf, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nXsf.csv")
nXsf <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nXsf.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
Xsf <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/Xsf.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)


strat <- rbind(Xsf,nXsf)

strat <- strat %>%
  rename(Type = type)


strat$Extreme <- NA
strat$Extreme[grep("^Extreme_Class_6mModerate2SevereD_Wrs", strat$X)] <- "M2SDWrs"
strat$Extreme[grep("^Extreme_Class_12mModerate2SevereD_Wrs", strat$X)] <- "M2SDWrs"

strat$Extreme[grep("^Extreme_Class_6mSevere2ExceptionalD_Imp", strat$X)] <- "S2EDImp"
strat$Extreme[grep("^Extreme_Class_12mSevere2ExceptionalD_Imp", strat$X)] <- "S2EDImp"

strat$Extreme[grep("^Extreme_Class_6mModerate2SevereD_Imp", strat$X)] <- "M2SDImp"
strat$Extreme[grep("^Extreme_Class_12mModerate2SevereD_Imp", strat$X)] <- "M2SDImp"

strat$Extreme[grep("^Extreme_Class_6mSevere2ExceptionalD_Wrs", strat$X)] <- "S2EDWrs"
strat$Extreme[grep("^Extreme_Class_12mSevere2ExceptionalD_Wrs", strat$X)] <- "S2EDWrs"

strat$Extreme[grep("^Extreme_Class_6mModerate2SevereW", strat$X)] <- "wet"
strat$Extreme[grep("^Extreme_Class_12mModerate2SevereW", strat$X)] <- "wet"

unique(strat$Extreme)
strat <- strat %>%
  filter(!is.na(Extreme))

shapefile_path <- "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/cb_2018_us_county_5m/cb_2018_us_county_5m.shp"
county_shapefile <- read_sf(shapefile_path)
conus_shapefile <- county_shapefile[which(county_shapefile$STATEFP %in% c("01", "04", "05", "06", "08", "09", "10", "11", "12", "13", "16", "17", "18", "19", "20", "21", "22", "23", "24", "25", "26", "27", "28", "29", "30", "31", "32", "33", "34", "35", "36", "37", "38", "39", "40", "41", "42", "44", "45", "46", "47", "48", "49", "50", "51", "53", "54", "55", "56")), ]
conus_shapefile$GEOID <- as.numeric(conus_shapefile$GEOID)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Age_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
B1<- coef(summary(M2SDImp_fr))
B1$Extreme <- "M2SDImp"
B1$Type <-"Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$Covariate <- "Age_1"
B1$Group <- "Age"
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Age1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Exc_county_summary_Age1.csv", row.names = FALSE)



beep <- function() {
  system("osascript -e 'beep 1'")
}
test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Age_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
#M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
M2SDImp_fr <- rma(Estimate, sei=Std..Error, data=test3, control=list(optimizer="optim", optmethod="Nelder-Mead", maxiter=10000))
beep()

B2<- coef(summary(M2SDImp_fr))
B2$Extreme <- "M2SDImp"
B2$Type <-"Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$Covariate <- "Age_2"
B2$Group <- "Age"
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Age2.jpg", width = 8, height = 6, dpi = 300)
beep()
TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Exc_county_summary_Age2.csv", row.names = FALSE)




test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Race_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
C1<- coef(summary(M2SDImp_fr))
C1$Extreme <- "M2SDImp"
C1$Type <-"Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$Covariate <- "Race_1"
C1$Group <- "Race"
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_race1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Exc_county_summary_race1.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Race_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
C2<- coef(summary(M2SDImp_fr))
C2$Extreme <- "M2SDImp"
C2$Type <-"Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$Covariate <- "Race_2"
C2$Group <- "Race"
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_race2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Exc_county_summary_race2.csv", row.names = FALSE)





test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Sex_F"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
D1<- coef(summary(M2SDImp_fr))
D1$Extreme <- "M2SDImp"
D1$Type <-"Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$Covariate <- "Sex_F"
D1$Group <- "Sex"
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_sexf.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Exc_county_summary_sex_f.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Sex_M"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
D2<- coef(summary(M2SDImp_fr))
D2$Extreme <- "M2SDImp"
D2$Type <-"Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$Covariate <- "Sex_M"
D2$Group <- "Sex"
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Sex_M.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$v %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Exc_county_summary_Sex_M.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="urb_metro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
E1<- coef(summary(M2SDImp_fr))
E1$Extreme <- "M2SDImp"
E1$Type <-"Firearm"
E1$Duration<-12
E1$nrm <- n
E1$ntot <- ntot
E1$IRR <- exp(E1$estimate)
E1$IRR_L <- exp(E1$ci.lb)
E1$IRR_U <- exp(E1$ci.ub)
E1$Covariate <- "urb_metro"
E1$Group <- "Urbanicity"
E1$prcnt <- (E1$nrm/E1$ntot)*100
E1$certainty <- ifelse(E1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_urb_metro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Exc_county_summary_urb_metro.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="urb_nonmetro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
E2<- coef(summary(M2SDImp_fr))
E2$Extreme <- "M2SDImp"
E2$Type <-"Firearm"
E2$Duration<-12
E2$nrm <- n
E2$ntot <- ntot
E2$IRR <- exp(E2$estimate)
E2$IRR_L <- exp(E2$ci.lb)
E2$IRR_U <- exp(E2$ci.ub)
E2$Covariate <- "urb_nonmetro"
E2$Group <- "Urbanicity"
E2$prcnt <- (E2$nrm/E2$ntot)*100
E2$certainty <- ifelse(E2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_urb_nonmetro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDImp_12_Exc_county_summary_urb_nonmetro.csv", row.names = FALSE)

f_M2SDImp_meta <- rbind(B1, B2, C1, C2, D1, D2, E1, E2)

#################################################################################################################################################.    M2SDWrs
#################################################################################################################################################.    M2SDWrs

test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Age_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
B1<- coef(summary(M2SDWrs_fr))
B1$Extreme <- "M2SDWrs"
B1$Type <-"Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$Covariate <- "Age_1"
B1$Group <- "Age"
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Age1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_Age1.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Age_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
B2<- coef(summary(M2SDWrs_fr))
B2$Extreme <- "M2SDWrs"
B2$Type <-"Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$Covariate <- "Age_2"
B2$Group <- "Age"
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Age2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_Age2.csv", row.names = FALSE)
# 

test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Race_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
C1<- coef(summary(M2SDWrs_fr))
C1$Extreme <- "M2SDWrs"
C1$Type <-"Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$Covariate <- "Race_1"
C1$Group <- "Race"
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_race1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_race1.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Race_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
C2<- coef(summary(M2SDWrs_fr))
C2$Extreme <- "M2SDWrs"
C2$Type <-"Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$Covariate <- "Race_2"
C2$Group <- "Race"
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_race2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_race2.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Sex_F"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
D1<- coef(summary(M2SDWrs_fr))
D1$Extreme <- "M2SDWrs"
D1$Type <-"Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$Covariate <- "Sex_F"
D1$Group <- "Sex"
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_sexf.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_sex_f.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Sex_M"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
D2<- coef(summary(M2SDWrs_fr))
D2$Extreme <- "M2SDWrs"
D2$Type <-"Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$Covariate <- "Sex_M"
D2$Group <- "Sex"
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Sex_M.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_Sex_M.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="urb_metro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
E1<- coef(summary(M2SDWrs_fr))
E1$Extreme <- "M2SDWrs"
E1$Type <-"Firearm"
E1$Duration<-12
E1$nrm <- n
E1$ntot <- ntot
E1$IRR <- exp(E1$estimate)
E1$IRR_L <- exp(E1$ci.lb)
E1$IRR_U <- exp(E1$ci.ub)
E1$Covariate <- "urb_metro"
E1$Group <- "Urbanicity"
E1$prcnt <- (E1$nrm/E1$ntot)*100
E1$certainty <- ifelse(E1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_urb_metro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_urb_metro.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="urb_nonmetro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
E2<- coef(summary(M2SDWrs_fr))
E2$Extreme <- "M2SDWrs"
E2$Type <-"Firearm"
E2$Duration<-12
E2$nrm <- n
E2$ntot <- ntot
E2$IRR <- exp(E2$estimate)
E2$IRR_L <- exp(E2$ci.lb)
E2$IRR_U <- exp(E2$ci.ub)
E2$Covariate <- "urb_nonmetro"
E2$Group <- "Urbanicity"
E2$prcnt <- (E2$nrm/E2$ntot)*100
E2$certainty <- ifelse(E2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataInc, fill = "white", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_urb_nonmetro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_urb_nonmetro.csv", row.names = FALSE)

f_M2SDWrs_meta <- rbind(B1, B2, C1, C2, D1, D2, E1, E2)


#################################################################################################################################################.    S2EDImp
#################################################################################################################################################.    S2EDImp
rm(test2)
test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Age_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
B1<- coef(summary(S2EDImp_fr))
B1$Extreme <- "S2EDImp"
B1$Type <-"Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$Covariate <- "Age_1"
B1$Group <- "Age"
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Age1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Exc_county_summary_Age1.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Age_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
B2<- coef(summary(S2EDImp_fr))
B2$Extreme <- "S2EDImp"
B2$Type <-"Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$Covariate <- "Age_2"
B2$Group <- "Age"
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Age2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Exc_county_summary_Age2.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Race_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
C1<- coef(summary(S2EDImp_fr))
C1$Extreme <- "S2EDImp"
C1$Type <-"Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$Covariate <- "Race_1"
C1$Group <- "Race"
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_race1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Exc_county_summary_race1.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Race_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
C2<- coef(summary(S2EDImp_fr))
C2$Extreme <- "S2EDImp"
C2$Type <-"Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$Covariate <- "Race_2"
C2$Group <- "Race"
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_race2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Exc_county_summary_race2.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Sex_F"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
#S2EDImp_fr <- rma(Estimate, sei=Std..Error, data=test3, control=list(optimizer="optim", optmethod="Nelder-Mead", maxiter=10000))

D1<- coef(summary(S2EDImp_fr))
D1$Extreme <- "S2EDImp"
D1$Type <-"Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$Covariate <- "Sex_F"
D1$Group <- "Sex"
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_sexf.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Exc_county_summary_sex_f.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Sex_M"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
D2<- coef(summary(S2EDImp_fr))
D2$Extreme <- "S2EDImp"
D2$Type <-"Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$Covariate <- "Sex_M"
D2$Group <- "Sex"
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Sex_M.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Exc_county_summary_Sex_M.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="urb_metro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
E1<- coef(summary(S2EDImp_fr))
E1$Extreme <- "S2EDImp"
E1$Type <-"Firearm"
E1$Duration<-12
E1$nrm <- n
E1$ntot <- ntot
E1$IRR <- exp(E1$estimate)
E1$IRR_L <- exp(E1$ci.lb)
E1$IRR_U <- exp(E1$ci.ub)
E1$Covariate <- "urb_metro"
E1$Group <- "Urbanicity"
E1$prcnt <- (E1$nrm/E1$ntot)*100
E1$certainty <- ifelse(E1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_urb_metro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Exc_county_summary_urb_metro.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="urb_nonmetro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
E2<- coef(summary(S2EDImp_fr))
E2$Extreme <- "S2EDImp"
E2$Type <-"Firearm"
E2$Duration<-12
E2$nrm <- n
E2$ntot <- ntot
E2$IRR <- exp(E2$estimate)
E2$IRR_L <- exp(E2$ci.lb)
E2$IRR_U <- exp(E2$ci.ub)
E2$Covariate <- "urb_nonmetro"
E2$Group <- "Urbanicity"
E2$prcnt <- (E2$nrm/E2$ntot)*100
E2$certainty <- ifelse(E2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_urb_nonmetro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDImp_12_Exc_county_summary_urb_nonmetro.csv", row.names = FALSE)

f_S2EDImp_meta <- rbind(B1, B2, C1, C2, D1, D2, E1, E2)


#################################################################################################################################################.    S2EDWrs
#################################################################################################################################################.    S2EDWrs

test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Age_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
B1<- coef(summary(S2EDWrs_fr))
B1$Extreme <- "S2EDWrs"
B1$Type <-"Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$Covariate <- "Age_1"
B1$Group <- "Age"
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Age1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Exc_county_summary_Age1.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Age_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
B2<- coef(summary(S2EDWrs_fr))
B2$Extreme <- "S2EDWrs"
B2$Type <-"Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$Covariate <- "Age_2"
B2$Group <- "Age"
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Age2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Exc_county_summary_Age2.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Race_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
C1<- coef(summary(S2EDWrs_fr))
C1$Extreme <- "S2EDWrs"
C1$Type <-"Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$Covariate <- "Race_1"
C1$Group <- "Race"
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_race1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Exc_county_summary_race1.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Race_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
C2<- coef(summary(S2EDWrs_fr))
C2$Extreme <- "S2EDWrs"
C2$Type <-"Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$Covariate <- "Race_2"
C2$Group <- "Race"
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_race2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Exc_county_summary_race2.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Sex_F"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
D1<- coef(summary(S2EDWrs_fr))
D1$Extreme <- "S2EDWrs"
D1$Type <-"Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$Covariate <- "Sex_F"
D1$Group <- "Sex"
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_sexf.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Exc_county_summary_sex_f.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Sex_M"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
D2<- coef(summary(S2EDWrs_fr))
D2$Extreme <- "S2EDWrs"
D2$Type <-"Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$Covariate <- "Sex_M"
D2$Group <- "Sex"
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Sex_M.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Exc_county_summary_Sex_M.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="urb_metro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
E1<- coef(summary(S2EDWrs_fr))
E1$Extreme <- "S2EDWrs"
E1$Type <-"Firearm"
E1$Duration<-12
E1$nrm <- n
E1$ntot <- ntot
E1$IRR <- exp(E1$estimate)
E1$IRR_L <- exp(E1$ci.lb)
E1$IRR_U <- exp(E1$ci.ub)
E1$Covariate <- "urb_metro"
E1$Group <- "Urbanicity"
E1$prcnt <- (E1$nrm/E1$ntot)*100
E1$certainty <- ifelse(E1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_urb_metro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Exc_county_summary_urb_metro.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="urb_nonmetro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
E2<- coef(summary(S2EDWrs_fr))
E2$Extreme <- "S2EDWrs"
E2$Type <-"Firearm"
E2$Duration<-12
E2$nrm <- n
E2$ntot <- ntot
E2$IRR <- exp(E2$estimate)
E2$IRR_L <- exp(E2$ci.lb)
E2$IRR_U <- exp(E2$ci.ub)
E2$Covariate <- "urb_nonmetro"
E2$Group <- "Urbanicity"
E2$prcnt <- (E2$nrm/E2$ntot)*100
E2$certainty <- ifelse(E2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_urb_nonmetro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_S2EDWrs_12_Exc_county_summary_urb_nonmetro.csv", row.names = FALSE)

f_S2EDWrs_meta <- rbind(B1,B2, C1, C2, D1, D2, E1, E2)


#################################################################################################################################################.    M2SDImp
#################################################################################################################################################.    M2SDImp

test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Age_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
B1<- coef(summary(M2SDImp_fr))
B1$Extreme <- "M2SDImp"
B1$Type <-"Non_Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$Covariate <- "Age_1"
B1$Group <- "Age"
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/nF_M2SDImp_12_Age1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Exc_county_summary_Age1.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Age_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
B2<- coef(summary(M2SDImp_fr))
B2$Extreme <- "M2SDImp"
B2$Type <-"Non_Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$Covariate <- "Age_2"
B2$Group <- "Age"
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Age2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Exc_county_summary_Age2.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Race_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
C1<- coef(summary(M2SDImp_fr))
C1$Extreme <- "M2SDImp"
C1$Type <-"Non_Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$Covariate <- "Race_1"
C1$Group <- "Race"
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_race1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Exc_county_summary_race1.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Race_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
C2<- coef(summary(M2SDImp_fr))
C2$Extreme <- "M2SDImp"
C2$Type <-"Non_Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$Covariate <- "Race_2"
C2$Group <- "Race"
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_race2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Exc_county_summary_race2.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Sex_F"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
D1<- coef(summary(M2SDImp_fr))
D1$Extreme <- "M2SDImp"
D1$Type <-"Non_Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$Covariate <- "Sex_F"
D1$Group <- "Sex"
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_sexf.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Exc_county_summary_sex_f.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="Sex_M"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
D2<- coef(summary(M2SDImp_fr))
D2$Extreme <- "M2SDImp"
D2$Type <-"Non_Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$Covariate <- "Sex_M"
D2$Group <- "Sex"
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Sex_M.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Exc_county_summary_Sex_M.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="urb_metro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
E1<- coef(summary(M2SDImp_fr))
E1$Extreme <- "M2SDImp"
E1$Type <-"Non_Firearm"
E1$Duration<-12
E1$nrm <- n
E1$ntot <- ntot
E1$IRR <- exp(E1$estimate)
E1$IRR_L <- exp(E1$ci.lb)
E1$IRR_U <- exp(E1$ci.ub)
E1$Covariate <- "urb_metro"
E1$Group <- "Urbanicity"
E1$prcnt <- (E1$nrm/E1$ntot)*100
E1$certainty <- ifelse(E1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_urb_metro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Exc_county_summary_urb_metro.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDImp" & strat$Duration==12 &strat$Covariate=="urb_nonmetro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
E2<- coef(summary(M2SDImp_fr))
E2$Extreme <- "M2SDImp"
E2$Type <-"Non_Firearm"
E2$Duration<-12
E2$nrm <- n
E2$ntot <- ntot
E2$IRR <- exp(E2$estimate)
E2$IRR_L <- exp(E2$ci.lb)
E2$IRR_U <- exp(E2$ci.ub)
E2$Covariate <- "urb_nonmetro"
E2$Group <- "Urbanicity"
E2$prcnt <- (E2$nrm/E2$ntot)*100
E2$certainty <- ifelse(E2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_urb_nonmetro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDImp_12_Exc_county_summary_urb_nonmetro.csv", row.names = FALSE)

nf_M2SDImp_meta <- rbind(B1, B2, C1, C2, D1, D2, E1, E2)

#################################################################################################################################################.    M2SDWrs
#################################################################################################################################################.    M2SDWrs

test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Age_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
B1<- coef(summary(M2SDWrs_fr))
B1$Extreme <- "M2SDWrs"
B1$Type <-"Non_Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$Covariate <- "Age_1"
B1$Group <- "Age"
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Age1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Exc_county_summary_Age1.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Age_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
B2<- coef(summary(M2SDWrs_fr))
B2$Extreme <- "M2SDWrs"
B2$Type <-"Non_Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$Covariate <- "Age_2"
B2$Group <- "Age"
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Age2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Exc_county_summary_Age2.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Race_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
C1<- coef(summary(M2SDWrs_fr))
C1$Extreme <- "M2SDWrs"
C1$Type <-"Non_Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$Covariate <- "Race_1"
C1$Group <- "Race"
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_race1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Exc_county_summary_race1.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Race_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
C2<- coef(summary(M2SDWrs_fr))
C2$Extreme <- "M2SDWrs"
C2$Type <-"Non_Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$Covariate <- "Race_2"
C2$Group <- "Race"
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_race2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Exc_county_summary_race2.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Sex_F"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
D1<- coef(summary(M2SDWrs_fr))
D1$Extreme <- "M2SDWrs"
D1$Type <-"Non_Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$Covariate <- "Sex_F"
D1$Group <- "Sex"
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_sexf.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Exc_county_summary_sex_f.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="Sex_M"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
D2<- coef(summary(M2SDWrs_fr))
D2$Extreme <- "M2SDWrs"
D2$Type <-"Non_Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$Covariate <- "Sex_M"
D2$Group <- "Sex"
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Sex_M.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Exc_county_summary_Sex_M.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="urb_metro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
E1<- coef(summary(M2SDWrs_fr))
E1$Extreme <- "M2SDWrs"
E1$Type <-"Non_Firearm"
E1$Duration<-12
E1$nrm <- n
E1$ntot <- ntot
E1$IRR <- exp(E1$estimate)
E1$IRR_L <- exp(E1$ci.lb)
E1$IRR_U <- exp(E1$ci.ub)
E1$Covariate <- "urb_metro"
E1$Group <- "Urbanicity"
E1$prcnt <- (E1$nrm/E1$ntot)*100
E1$certainty <- ifelse(E1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_urb_metro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_Exc_county_summary_urb_metro.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="M2SDWrs" & strat$Duration==12 &strat$Covariate=="urb_nonmetro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
M2SDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
E2<- coef(summary(M2SDWrs_fr))
E2$Extreme <- "M2SDWrs"
E2$Type <-"Non_Firearm"
E2$Duration<-12
E2$nrm <- n
E2$ntot <- ntot
E2$IRR <- exp(E2$estimate)
E2$IRR_L <- exp(E2$ci.lb)
E2$IRR_U <- exp(E2$ci.ub)
E2$Covariate <- "urb_nonmetro"
E2$Group <- "Urbanicity"
E2$prcnt <- (E2$nrm/E2$ntot)*100
E2$certainty <- ifelse(E2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataInc, fill = "white", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_M2SDWrs_12_urb_nonmetro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/F_M2SDWrs_12_Exc_county_summary_urb_nonmetro.csv", row.names = FALSE)

nf_M2SDWrs_meta <- rbind(B1, B2, C1, C2, D1, D2, E1, E2)


#################################################################################################################################################.    S2EDImp
#################################################################################################################################################.    S2EDImp

test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Age_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
B1<- coef(summary(S2EDImp_fr))
B1$Extreme <- "S2EDImp"
B1$Type <-"Non_Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$Covariate <- "Age_1"
B1$Group <- "Age"
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Age1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Exc_county_summary_Age1.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Age_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
B2<- coef(summary(S2EDImp_fr))
B2$Extreme <- "S2EDImp"
B2$Type <-"Non_Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$Covariate <- "Age_2"
B2$Group <- "Age"
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Age2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Exc_county_summary_Age2.csv", row.names = FALSE)




test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Race_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
C1<- coef(summary(S2EDImp_fr))
C1$Extreme <- "S2EDImp"
C1$Type <-"Non_Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$Covariate <- "Race_1"
C1$Group <- "Race"
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_race1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Exc_county_summary_race1.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Race_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
C2<- coef(summary(S2EDImp_fr))
C2$Extreme <- "S2EDImp"
C2$Type <-"Non_Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$Covariate <- "Race_2"
C2$Group <- "Race"
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_race2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Exc_county_summary_race2.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Sex_F"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
D1<- coef(summary(S2EDImp_fr))
D1$Extreme <- "S2EDImp"
D1$Type <-"Non_Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$Covariate <- "Sex_F"
D1$Group <- "Sex"
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_sexf.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Exc_county_summary_sex_f.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="Sex_M"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
D2<- coef(summary(S2EDImp_fr))
D2$Extreme <- "S2EDImp"
D2$Type <-"Non_Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$Covariate <- "Sex_M"
D2$Group <- "Sex"
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Sex_M.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Exc_county_summary_Sex_M.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="urb_metro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
E1<- coef(summary(S2EDImp_fr))
E1$Extreme <- "S2EDImp"
E1$Type <-"Non_Firearm"
E1$Duration<-12
E1$nrm <- n
E1$ntot <- ntot
E1$IRR <- exp(E1$estimate)
E1$IRR_L <- exp(E1$ci.lb)
E1$IRR_U <- exp(E1$ci.ub)
E1$Covariate <- "urb_metro"
E1$Group <- "Urbanicity"
E1$prcnt <- (E1$nrm/E1$ntot)*100
E1$certainty <- ifelse(E1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_urb_metro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Exc_county_summary_urb_metro.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDImp" & strat$Duration==12 &strat$Covariate=="urb_nonmetro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDImp_fr<-rma(Estimate, sei=Std..Error, data=test3)
E2<- coef(summary(S2EDImp_fr))
E2$Extreme <- "S2EDImp"
E2$Type <-"Non_Firearm"
E2$Duration<-12
E2$nrm <- n
E2$ntot <- ntot
E2$IRR <- exp(E2$estimate)
E2$IRR_L <- exp(E2$ci.lb)
E2$IRR_U <- exp(E2$ci.ub)
E2$Covariate <- "urb_nonmetro"
E2$Group <- "Urbanicity"
E2$prcnt <- (E2$nrm/E2$ntot)*100
E2$certainty <- ifelse(E2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_urb_nonmetro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDImp_12_Exc_county_summary_urb_nonmetro.csv", row.names = FALSE)

nf_S2EDImp_meta <- rbind(B1, B2, C1, C2, D1, D2, E1, E2)



#################################################################################################################################################.    S2EDWrs
#################################################################################################################################################.    S2EDWrs

test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Age_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
B1<- coef(summary(S2EDWrs_fr))
B1$Extreme <- "S2EDWrs"
B1$Type <-"Non_Firearm"
B1$Duration<-12
B1$nrm <- n
B1$ntot <- ntot
B1$IRR <- exp(B1$estimate)
B1$IRR_L <- exp(B1$ci.lb)
B1$IRR_U <- exp(B1$ci.ub)
B1$Covariate <- "Age_1"
B1$Group <- "Age"
B1$prcnt <- (B1$nrm/B1$ntot)*100
B1$certainty <- ifelse(B1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Age1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Exc_county_summary_Age1.csv", row.names = FALSE)



test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Age_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
B2<- coef(summary(S2EDWrs_fr))
B2$Extreme <- "S2EDWrs"
B2$Type <-"Non_Firearm"
B2$Duration<-12
B2$nrm <- n
B2$ntot <- ntot
B2$IRR <- exp(B2$estimate)
B2$IRR_L <- exp(B2$ci.lb)
B2$IRR_U <- exp(B2$ci.ub)
B2$Covariate <- "Age_2"
B2$Group <- "Age"
B2$prcnt <- (B2$nrm/B2$ntot)*100
B2$certainty <- ifelse(B2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Age2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Exc_county_summary_Age2.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Race_1"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
C1<- coef(summary(S2EDWrs_fr))
C1$Extreme <- "S2EDWrs"
C1$Type <-"Non_Firearm"
C1$Duration<-12
C1$nrm <- n
C1$ntot <- ntot
C1$IRR <- exp(C1$estimate)
C1$IRR_L <- exp(C1$ci.lb)
C1$IRR_U <- exp(C1$ci.ub)
C1$Covariate <- "Race_1"
C1$Group <- "Race"
C1$prcnt <- (C1$nrm/C1$ntot)*100
C1$certainty <- ifelse(C1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_race1.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Exc_county_summary_race1.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Race_2"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
C2<- coef(summary(S2EDWrs_fr))
C2$Extreme <- "S2EDWrs"
C2$Type <-"Non_Firearm"
C2$Duration<-12
C2$nrm <- n
C2$ntot <- ntot
C2$IRR <- exp(C2$estimate)
C2$IRR_L <- exp(C2$ci.lb)
C2$IRR_U <- exp(C2$ci.ub)
C2$Covariate <- "Race_2"
C2$Group <- "Race"
C2$prcnt <- (C2$nrm/C2$ntot)*100
C2$certainty <- ifelse(C2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_race2.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Exc_county_summary_race2.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Sex_F"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
D1<- coef(summary(S2EDWrs_fr))
D1$Extreme <- "S2EDWrs"
D1$Type <-"Non_Firearm"
D1$Duration<-12
D1$nrm <- n
D1$ntot <- ntot
D1$IRR <- exp(D1$estimate)
D1$IRR_L <- exp(D1$ci.lb)
D1$IRR_U <- exp(D1$ci.ub)
D1$Covariate <- "Sex_F"
D1$Group <- "Sex"
D1$prcnt <- (D1$nrm/D1$ntot)*100
D1$certainty <- ifelse(D1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_sexf.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Exc_county_summary_sex_f.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="Sex_M"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
D2<- coef(summary(S2EDWrs_fr))
D2$Extreme <- "S2EDWrs"
D2$Type <-"Non_Firearm"
D2$Duration<-12
D2$nrm <- n
D2$ntot <- ntot
D2$IRR <- exp(D2$estimate)
D2$IRR_L <- exp(D2$ci.lb)
D2$IRR_U <- exp(D2$ci.ub)
D2$Covariate <- "Sex_M"
D2$Group <- "Sex"
D2$prcnt <- (D2$nrm/D2$ntot)*100
D2$certainty <- ifelse(D2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Sex_M.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Exc_county_summary_Sex_M.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="urb_metro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
E1<- coef(summary(S2EDWrs_fr))
E1$Extreme <- "S2EDWrs"
E1$Type <-"Non_Firearm"
E1$Duration<-12
E1$nrm <- n
E1$ntot <- ntot
E1$IRR <- exp(E1$estimate)
E1$IRR_L <- exp(E1$ci.lb)
E1$IRR_U <- exp(E1$ci.ub)
E1$Covariate <- "urb_metro"
E1$Group <- "Urbanicity"
E1$prcnt <- (E1$nrm/E1$ntot)*100
E1$certainty <- ifelse(E1$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_urb_metro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Exc_county_summary_urb_metro.csv", row.names = FALSE)


test2 <- strat[(strat$Type=="Non_Firearm" & strat$Extreme=="S2EDWrs" & strat$Duration==12 &strat$Covariate=="urb_nonmetro"),]
ntot <- nrow(test2)
n <- nrow(test2[test2$Std..Error>2,])
test3 <- test2[!(test2$Std..Error>2),]
S2EDWrs_fr<-rma(Estimate, sei=Std..Error, data=test3)
E2<- coef(summary(S2EDWrs_fr))
E2$Extreme <- "S2EDWrs"
E2$Type <-"Non_Firearm"
E2$Duration<-12
E2$nrm <- n
E2$ntot <- ntot
E2$IRR <- exp(E2$estimate)
E2$IRR_L <- exp(E2$ci.lb)
E2$IRR_U <- exp(E2$ci.ub)
E2$Covariate <- "urb_nonmetro"
E2$Group <- "Urbanicity"
E2$prcnt <- (E2$nrm/E2$ntot)*100
E2$certainty <- ifelse(E2$prcnt <15, 'High', 'Low')
test1Inc <- test2[!(test2$Std..Error>2),]
test1Exc <- test2[(test2$Std..Error>2),]
IncCounties <- unique(test1Inc$county)
ExcCounties <- unique(test1Exc$county)
merged_dataInc <- merge(conus_shapefile, test1Inc, by.x = "GEOID", by.y = "county", all.y = TRUE)
merged_dataExc <- merge(conus_shapefile, test1Exc, by.x = "GEOID", by.y = "county", all.y = TRUE)
ggplot() +
  geom_sf(data = conus_shapefile, fill = "lightblue", color = "black") +
  geom_sf(data = merged_dataExc, aes(fill = Duration), color = "black") +
  theme_void() +
  theme(legend.position = "none")
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_urb_nonmetro.jpg", width = 8, height = 6, dpi = 300)

TotSummExclCnty <- DtDr4[DtDr4$fips5d %in% ExcCounties,]
TotSummExclCnty <- TotSummExclCnty %>%
  select(-State)

county_summary <- TotSummExclCnty %>%
  group_by(fips5d) %>%
  summarise(
    Total_Population = mean(Population),
    FR_Suicide_Incidence_Rate = (sum(Firearm_Suicide)/mean(Population)) * 100000,
    NFR_Suicide_Incidence_Rate = (sum(Non_Firearm_Suicide)/mean(Population)) * 100000,
    M2SDImp_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Imp") / n() * 100,
    M2SDWrs_Percentage = sum(Extreme_Class_12m == "Moderate2SevereD_Wrs") / n() * 100,
    S2EDImp_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Imp") / n() * 100,
    S2EDWrs_Percentage = sum(Extreme_Class_12m == "Severe2ExceptionalD_Wrs") / n() * 100)

summ<-summary(county_summary)
write.csv(summ, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/nF_S2EDWrs_12_Exc_county_summary_urb_nonmetro.csv", row.names = FALSE)

nf_S2EDWrs_meta <- rbind(B1, B2, C1, C2, D1, D2, E1, E2)

meta_strat <- rbind(f_M2SDImp_meta, f_M2SDWrs_meta, f_S2EDImp_meta,f_S2EDWrs_meta,nf_M2SDImp_meta,nf_M2SDWrs_meta,nf_S2EDImp_meta,nf_S2EDWrs_meta)

write.csv(meta_strat, "/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/meta_strat.csv", row.names = FALSE)



meta_strat$Covariate[meta_strat$Covariate=="Age_1"]<- "20-64"
meta_strat$Covariate[meta_strat$Covariate=="Age_2"]<- ">65"
meta_strat$Covariate[meta_strat$Covariate=="Race_1"]<- "White"
meta_strat$Covariate[meta_strat$Covariate=="Race_2"]<- "Non-White"
meta_strat$Covariate[meta_strat$Covariate=="Sex_M"]<- "Male"
meta_strat$Covariate[meta_strat$Covariate=="Sex_F"]<- "Female"
meta_strat$Covariate[meta_strat$Covariate=="urb_metro"]<- "Metro"
meta_strat$Covariate[meta_strat$Covariate=="urb_nonmetro"]<- "N_Metro"

meta_strat$Covariate <- factor(meta_strat$Covariate,      # Reordering group factor levels
                               levels = c("20-64", ">65", "Male", "Female", "White","Non-White", "Metro", "N_Metro"))
meta_strat$Duration <- as.character(meta_strat$Duration)
meta_strat$Group <- factor(meta_strat$Group,      # Reordering group factor levels
                           levels = c("Age","Sex","Race","Urbanicity"))

colnames(meta_strat)[7]<- "Drought_Severity"
meta_strat$Drought_Severity[meta_strat$Drought_Severity=="M2SDImp"]<-"Improving M2SD"
meta_strat$Drought_Severity[meta_strat$Drought_Severity=="S2EDImp"]<-"Improving S2ED"
meta_strat$Drought_Severity[meta_strat$Drought_Severity=="M2SDWrs"]<-"Worsening M2SD"
meta_strat$Drought_Severity[meta_strat$Drought_Severity=="S2EDWrs"]<-"Worsening S2ED"

meta_strat$Drought_Severity <- factor(meta_strat$Drought_Severity,      # Reordering group factor levels
                                      levels = c("Worsening M2SD", "Worsening S2ED","Improving S2ED","Improving M2SD"))
meta_strat$certainty <- factor(meta_strat$certainty,      # Reordering group factor levels
                               levels = c("High", "Low",""))
pd <- position_dodge(0.9)
P <- meta_strat %>%
  mutate(Duration = fct_relevel(Duration, "12")) %>%
  ggplot(aes(x = Covariate, y = IRR, shape = Drought_Severity, group = Drought_Severity, colour = certainty)) +
  geom_errorbar(aes(ymin = IRR_L, ymax = IRR_U), colour = "black", width = 0.5, position = pd, size = 0.8) +
  geom_point(position = pd, size = 4.5) +
  geom_hline(yintercept = 1.0, linetype = "dashed", color = "red", size = 1) +
  scale_colour_manual(values = c("black", "grey", "white")) +
  labs(colour = "Certainty", shape = "Drought Severity") +
  scale_shape_manual(values = c(16, 15, 17, 18)) +
  theme_bw() +
  theme(
    axis.text.x = element_text(size = 18, angle = 90, vjust = 0.2),
    axis.text.y = element_text(size = 20),
    axis.title = element_text(size = 18, face = "bold"),
    legend.position = "bottom"  # Move legend to the bottom
  )

P2 <- P +
  facet_grid(Type ~ Group, scales = "free_x") +
  theme(strip.text = element_text(size = 14, face = "bold")) +
  theme(legend.text = element_text(size = 14)) +
  theme(legend.position = "right") +  # Move legend to the right side of the plot
  theme(axis.title.x = element_blank())

p3 <- P2 + labs(y = "Incidence Rate Ratio")
p3

ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/IRR_subgroup_meta.png")

########################################################### Total Population
###########################################################

Dtn_filtered <- Dtn[Dtn$AgeGr != 1, ]

Dtn_agg <- aggregate(x = Dtn_filtered[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                     FUN = sum,
                     by = list(Dtn_filtered$fips5d,Dtn_filtered$State.Abr.,Dtn_filtered$Year,Dtn_filtered$Month))
colnames(Dtn_agg)<-c("fips5d","State.x","Year","Month","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

# the number of lines should be about 708,396 if the #of counties is 3107*19years*12mont


test1<- Dtn_agg[Dtn_agg$fips5d==8014,]
test2<- Dtn_agg[eddi$FIPS==8014,]

#add the 8014 to eddi using the 8013 vales for drought 
new_rows <- eddi %>%
  filter(FIPS == 8013) %>%
  mutate(FIPS = 8014)
eddi2 <- bind_rows(eddi, new_rows)
eddi <- eddi2
############################ MERGE
eddi$Month <- as.integer(eddi$Month)
DtDr <- merge(Dtn_agg,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)


DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]
test <- DtDr2[is.na(DtDr2$eddi_01.usdm),]
summary(DtDr2)
L <-unique(DtDr2$fips5d)


DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"


# chnage the drstatus here for different tresholds
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus180pc=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus180pc=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus180pc=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus180pc=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)



#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

#DtDr4 <- DtDr2[!is.na(DtDr2$AgeGr),]
summary(DtDr4)
# # Growing season is defined from may-October ("1") and the other months are out of growing season 0
# DtDr4$GrowingSesaon[DtDr4$Month=="05"|DtDr4$Month=="06"|DtDr4$Month=="07"|DtDr4$Month=="08"|DtDr4$Month=="09"|DtDr4$Month=="10"] <- 1
# DtDr4$GrowingSesaon[DtDr4$Month=="01"|DtDr4$Month=="02"|DtDr4$Month=="03"|DtDr4$Month=="04"|DtDr4$Month=="11"|DtDr4$Month=="12"] <- 0
# rm(Temp)
#rm(eddi)
#rm(Dtn)
#Tempn <- Tempn[(Tempn$State=="NE"|Tempn$State=="KS"|Tempn$State=="MO"|Tempn$State=="IA"),]
Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
rm(DtDr3)
Tempn$month<-as.integer(Tempn$month)
Tempn$fips <- as.numeric(Tempn$fips)
Tempn <- Tempn[!(Tempn$year==1999),]

test1<- DtDr4[DtDr4$fips5d==51019,]
test2<- Tempn[Tempn$fips==51019,]

new_rows2 <- Tempn %>%
  filter(fips == 8013) %>%
  mutate(fips = 8014)
Tempn2 <- bind_rows(Tempn, new_rows2)
Tempn <- Tempn2


DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)

DtDr6 <- DtDr5[!is.na(DtDr5$Total_Suicide),]
summary(DtDr6)

DtDr6$AgeGr<-NULL


rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","Season","State.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "State" ,"cntfips","tmax","tmin","tmean","tmean_anomaly")

DtDr7 <- DtDr6[Varlist3]


colnames(DtDr7)[5]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)


# Find the position of the second occurrence of "State"
state_positions <- which(names(DtDr4) == "State")
second_state_position <- state_positions[2]  # Assumes there are at least two occurrences

# Drop the second occurrence of "State" column
DtDr4 <- DtDr4 %>%
  select(-second_state_position)

# Calculate the mortality rate for each drought category
result1 <- DtDr4 %>%
  group_by(Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result1$Type <-"Firearm"
result1$Var <- "Total Pop"

result2 <- DtDr4 %>%
  group_by(Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Non_Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result2$Type <-"NonFirearm"
result2$Var <- "Total Pop"

########################################################### Age
###########################################################

Dtn1 <- Dtn %>%
  filter(AgeGr != 1)

# Recode age groups as per your requirement
Dtn1 <- Dtn1 %>%
  mutate(
    AgeGr = case_when(
      AgeGr %in% c(2, 3) ~ 1,
      AgeGr == 4 ~ 2,
      TRUE ~ AgeGr
    )
  )
summary(Dtn1)



Dtn_agg_age <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$AgeGr))
colnames(Dtn_agg_age)<-c("fips5d","State","Year","Month","AgeGr","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

summary(Dtn_agg_age)





eddi$Month <- as.integer(eddi$Month)
DtDr <- merge(Dtn_agg_age,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)

DtDr2 <- DtDr2[!(DtDr2$State=="HI" | DtDr2$State=="AK"),]
test <- DtDr2[is.na(DtDr2$eddi_01.usdm),]
summary(DtDr2)
L <-unique(DtDr2$fips5d)


DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

##############################################

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]

Tempn$month<-as.integer(Tempn$month)
Tempn$fips <- as.numeric(Tempn$fips)
Tempn <- Tempn[!(Tempn$year==1999),]

test1<- DtDr4[DtDr4$fips5d==51019,]
test2<- Tempn[Tempn$fips==51019,]
test3<- Dtn[Dtn$fips5d==51019,]

new_rows2 <- Tempn %>%
  filter(fips == 8013) %>%
  mutate(fips = 8014)
Tempn2 <- bind_rows(Tempn, new_rows2)
Tempn <- Tempn2

rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)


DtDr6 <- DtDr5[!is.na(DtDr5$AgeGr.x),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","Season","State.x","AgeGr.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "State.y" ,"cntfips","tmax","tmin","tmean","tmean_anomaly")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[5]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)


# Calculate the mortality rate for each drought category
result3 <- DtDr4 %>%
  group_by(AgeGr.x, Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result3$Type <-"Firearm"
result3$Var <-"Age"
result3 <- result3 %>%
  mutate(Var = paste0(Var, "_", AgeGr.x))

result3 <- result3 %>%
  ungroup() %>%  # Remove grouping
  select(-AgeGr.x)

result4 <- DtDr4 %>%
  group_by(AgeGr.x,Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Non_Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result4$Type <-"NonFirearm"
result4$Var <-"Age"
result4 <- result4 %>%
  mutate(Var = paste0(Var, "_", AgeGr.x))
result4 <- result4 %>%
  ungroup() %>%  # Remove grouping
  select(-AgeGr.x)
########################################################### Race
###########################################################



Dtn2 <- Dtn1 %>%
  mutate(
    Race = case_when(
      Race %in% c(2,3) ~ 2,
      Race == 1 ~ 1,
      TRUE ~ Race
    )
  )

#aggregate based on age
Dtn_agg_race <- aggregate(x = Dtn2[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                          FUN = sum,
                          by = list(Dtn2$fips5d,Dtn2$State.Abr.,Dtn2$Year,Dtn2$Month, Dtn2$Race))
colnames(Dtn_agg_race)

colnames(Dtn_agg_race)<-c("fips5d","State.x","Year","Month","Race","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_race,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
summary(DtDr)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]


DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Race.x),]
summary(DtDr6)


rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Race.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "cntfips","tmax","tmin","tmean","tmean_anomaly", "Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)


# Calculate the mortality rate for each drought category
result5 <- DtDr4 %>%
  group_by(Race.x, Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result5$Type <-"Firearm"
result5$Var <-"Race"
result5 <- result5 %>%
  mutate(Var = paste0(Var, "_", Race.x))
result5 <- result5 %>%
  ungroup() %>%  # Remove grouping
  select(-Race.x)

result6 <- DtDr4 %>%
  group_by(Race.x,Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Non_Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result6$Type <-"NonFirearm"
result6$Var <-"Race"
result6 <- result6 %>%
  mutate(Var = paste0(Var, "_", Race.x))
result6 <- result6 %>%
  ungroup() %>%  # Remove grouping
  select(-Race.x)
########################################################### Sex
###########################################################
Dtn_agg_sex <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$Sex))
colnames(Dtn_agg_sex)<-c("fips5d","State.x","Year","Month","Sex","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_sex,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Sex.x),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Sex.x","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "State" ,"cntfips","tmax","tmin","tmean","tmean_anomaly","Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 


DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)

state_positions <- which(names(DtDr4) == "State")
second_state_position <- state_positions[2]  # Assumes there are at least two occurrences

# Drop the second occurrence of "State" column
DtDr4 <- DtDr4 %>%
  select(-second_state_position)



# Calculate the mortality rate for each drought category
result7 <- DtDr4 %>%
  group_by(Sex.x, Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result7$Type <-"Firearm"
result7$Var <-"Sex"
result7 <- result7 %>%
  mutate(Var = paste0(Var, "_", Sex.x))
result7 <- result7 %>%
  ungroup() %>%  # Remove grouping
  select(-Sex.x)


result8 <- DtDr4 %>%
  group_by(Sex.x,Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Non_Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result8$Type <-"NonFirearm"
result8$Var <-"Sex"
result8 <- result8 %>%
  mutate(Var = paste0(Var, "_", Sex.x))
result8 <- result8 %>%
  ungroup() %>%  # Remove grouping
  select(-Sex.x)
########################################################### Urbanicity
###########################################################

Dtn_agg_urb <- aggregate(x = Dtn1[c("Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")],
                         FUN = sum,
                         by = list(Dtn1$fips5d,Dtn1$State.Abr.,Dtn1$Year,Dtn1$Month, Dtn1$X2013.Binary))

colnames(Dtn_agg_urb)<-c("fips5d","State.x","Year","Month","Urbanicity","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population")

DtDr <- merge(Dtn_agg_urb,eddi, by.x=c("fips5d","Year","Month"),by.y=c("FIPS","Year","Month"), all=TRUE)
DtDr2 <- DtDr[!is.na(DtDr$Total_Suicide),]
summary(DtDr2)
DtDr2 <- DtDr2[!(DtDr2$State.x=="HI" | DtDr2$State.x=="AK"),]


DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==0]<-"None"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==0]<-"None"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==0]<-"None"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED1" | DtDr2$eddi_01.cat=="ED2") & (DtDr2$Dstatus1=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED1" | DtDr2$eddi_06.cat=="ED2") & (DtDr2$Dstatus6=="Improving")]<-"Moderate2SevereD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Worsening")]<-"Moderate2SevereD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED1" | DtDr2$eddi_12.cat=="ED2") & (DtDr2$Dstatus12=="Improving")]<-"Moderate2SevereD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==1 & (DtDr2$eddi_01.cat=="ED3" | DtDr2$eddi_01.cat=="ED4") & (DtDr2$Dstatus1=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==1 & (DtDr2$eddi_06.cat=="ED3" | DtDr2$eddi_06.cat=="ED4") & (DtDr2$Dstatus6=="Improving")]<-"Severe2ExceptionalD_Imp"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Worsening")]<-"Severe2ExceptionalD_Wrs"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==1 & (DtDr2$eddi_12.cat=="ED3" | DtDr2$eddi_12.cat=="ED4") & (DtDr2$Dstatus12=="Improving")]<-"Severe2ExceptionalD_Imp"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW1" | DtDr2$eddi_01.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW1" | DtDr2$eddi_06.cat=="EW2")]<-"Moderate2SevereW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW1" | DtDr2$eddi_12.cat=="EW2")]<-"Moderate2SevereW"

DtDr2$Extreme_Class_1m[DtDr2$dr_bin_1_wnd==-1 & (DtDr2$eddi_01.cat=="EW3" | DtDr2$eddi_01.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_6m[DtDr2$dr_bin_6_wnd==-1 & (DtDr2$eddi_06.cat=="EW3" | DtDr2$eddi_06.cat=="EW4")]<-"Severe2ExceptionalW"
DtDr2$Extreme_Class_12m[DtDr2$dr_bin_12_wnd==-1 & (DtDr2$eddi_12.cat=="EW3" | DtDr2$eddi_12.cat=="EW4")]<-"Severe2ExceptionalW"
summary(DtDr2)

#removing the zero population
DtDr2 <- DtDr2[!(DtDr2$Population==0),]
summary(DtDr)
summary(DtDr2)
DtDr4 <- DtDr2

summary(DtDr4)

Tempn <- Tempn[(Tempn$AgeGr==1 & Tempn$Race=="1"&Tempn$Sex=="F"),]
rm(DtDr2)
DtDr5 <- merge(DtDr4,Tempn, by.x=c("fips5d","Year","Month"),by.y=c("fips","year","month"), all=TRUE)
summary(DtDr5)
DtDr6 <- DtDr5[!is.na(DtDr5$Total_Suicide),]
summary(DtDr6)

rm(DtDr)
rm(DtDr4)
rm(DtDr5)
Varlist3 <- c("fips5d","Year","Month","State.x","Urbanicity","Total_Suicide","Firearm_Suicide","Non_Firearm_Suicide","Population",
              "Date", "CDI1", "CDI6", "CDI12", "time","Extreme_Class_1m" ,"Extreme_Class_6m" ,"Extreme_Class_12m",
              "cntfips","tmax","tmin","tmean","tmean_anomaly","Season")
colnames(DtDr6)

DtDr7 <- DtDr6[Varlist3]
colnames(DtDr7)[4]<-"State"
DtDr4 <-DtDr7
#rm(DtDr7)
summary(DtDr4)
DtDr4$CR[(DtDr4$State=="WA"|DtDr4$State=="OR"|DtDr4$State=="ID")] <- 1
DtDr4$CR[(DtDr4$State=="CA"|DtDr4$State=="NV")] <- 2
DtDr4$CR[(DtDr4$State=="MT"|DtDr4$State=="WY"|DtDr4$State=="ND"|DtDr4$State=="SD"|DtDr4$State=="NE")] <- 3
DtDr4$CR[(DtDr4$State=="UT"|DtDr4$State=="AZ"|DtDr4$State=="NM"|DtDr4$State=="CO")] <- 4
DtDr4$CR[(DtDr4$State=="KS"|DtDr4$State=="OK"|DtDr4$State=="TX"|DtDr4$State=="AR"|DtDr4$State=="LA"|DtDr4$State=="MS")] <- 5
DtDr4$CR[(DtDr4$State=="MN"|DtDr4$State=="IA"|DtDr4$State=="WI"|DtDr4$State=="MI")] <- 6
DtDr4$CR[(DtDr4$State=="MO"|DtDr4$State=="IL"|DtDr4$State=="IN"|DtDr4$State=="OH"|DtDr4$State=="WV"|DtDr4$State=="KY"|DtDr4$State=="TN")] <- 7
DtDr4$CR[(DtDr4$State=="ME"|DtDr4$State=="NH"|DtDr4$State=="NY"|DtDr4$State=="PA"|DtDr4$State=="MA"|DtDr4$State=="RI"|DtDr4$State=="CT"|DtDr4$State=="NJ"|DtDr4$State=="DE"|DtDr4$State=="MD"|DtDr4$State=="VT"|DtDr4$State=="DC")] <- 8
DtDr4$CR[(DtDr4$State=="AL"|DtDr4$State=="GA"|DtDr4$State=="FL"|DtDr4$State=="SC"|DtDr4$State=="NC"|DtDr4$State=="VA")] <- 9

DtDr4$CR_lb[DtDr4$CR==1] <-"Northwest" 
DtDr4$CR_lb[DtDr4$CR==2] <-"West" 
DtDr4$CR_lb[DtDr4$CR==3] <-"West North Central" 
DtDr4$CR_lb[DtDr4$CR==4] <-"Southwest" 
DtDr4$CR_lb[DtDr4$CR==5] <-"South" 
DtDr4$CR_lb[DtDr4$CR==6] <-"East North Central" 
DtDr4$CR_lb[DtDr4$CR==7] <-"Central" 
DtDr4$CR_lb[DtDr4$CR==8] <-"Northeast" 
DtDr4$CR_lb[DtDr4$CR==9] <-"Southeast" 

DtDr4$sYear <- (DtDr4$Year - mean(DtDr4$Year))/sd(DtDr4$Year)
DtDr4$Month <- as.numeric(DtDr4$Month)
# adding None to reference
DtDr4$Extreme_Class_1m <- factor(DtDr4$Extreme_Class_1m)
levels(DtDr4$Extreme_Class_1m)
DtDr4$Extreme_Class_1m <- relevel(DtDr4$Extreme_Class_1m, ref = 4)

DtDr4$Extreme_Class_6m <- factor(DtDr4$Extreme_Class_6m)
levels(DtDr4$Extreme_Class_6m)
DtDr4$Extreme_Class_6m <- relevel(DtDr4$Extreme_Class_6m, ref = 4)

DtDr4$Extreme_Class_12m <- factor(DtDr4$Extreme_Class_12m)
levels(DtDr4$Extreme_Class_12m)
DtDr4$Extreme_Class_12m <- relevel(DtDr4$Extreme_Class_12m, ref = 4)
summary(DtDr4)

DtDr4$Season <- factor(DtDr4$Season)
levels(DtDr4$Season)
DtDr4$Season <- relevel(DtDr4$Season, ref = 1)


# Calculate the mortality rate for each drought category
result9 <- DtDr4 %>%
  group_by(Urbanicity, Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result9$Type <-"Firearm"
result9$Var <-"Urbanicity"
result9 <- result9 %>%
  mutate(Var = paste0(Var, "_", Urbanicity))
result9 <- result9 %>%
  ungroup() %>%  # Remove grouping
  select(-Urbanicity)

result10 <- DtDr4 %>%
  group_by(Urbanicity,Extreme_Class_12m) %>%
  summarise(
    total_deaths = sum(Non_Firearm_Suicide, na.rm = TRUE),
    total_population = sum(Population, na.rm = TRUE)
  ) %>%
  mutate(
    mortality_rate = (total_deaths / total_population) * 1000000
  )

result10$Type <-"NonFirearm"
result10$Var <-"Urbanicity"
result10 <- result10 %>%
  mutate(Var = paste0(Var, "_", Urbanicity))
result10 <- result10 %>%
  ungroup() %>%  # Remove grouping
  select(-Urbanicity)

ARD <- rbind(result1, result2,result3,result4,result5,result6,result7,result8,result9, result10)
ARD$Extreme <- NA
ARD$Extreme[grep("^Moderate2SevereD_Wrs",ARD$Extreme_Class_12m)] <- "M2SDWrs"
ARD$Extreme[grep("^Moderate2SevereD_Wrs",ARD$Extreme_Class_12m)] <- "M2SDWrs"

ARD$Extreme[grep("^Severe2ExceptionalD_Imp",ARD$Extreme_Class_12m)] <- "S2EDImp"
ARD$Extreme[grep("^Severe2ExceptionalD_Imp",ARD$Extreme_Class_12m)] <- "S2EDImp"

ARD$Extreme[grep("^Moderate2SevereD_Imp",ARD$Extreme_Class_12m)] <- "M2SDImp"
ARD$Extreme[grep("^Moderate2SevereD_Imp",ARD$Extreme_Class_12m)] <- "M2SDImp"

ARD$Extreme[grep("^Severe2ExceptionalD_Wrs",ARD$Extreme_Class_12m)] <- "S2EDWrs"
ARD$Extreme[grep("^Severe2ExceptionalD_Wrs",ARD$Extreme_Class_12m)] <- "S2EDWrs"
ARD <- ARD[!is.na(ARD$Extreme),]


write.csv(ARD, file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/ARD.csv", row.names=FALSE)

############################################. Plotting ARD and IRR in a facet wrap plot
ARD <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/ARD.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)

ARDtp <- ARD[(ARD$Var=="Total Pop"),]

meta_us_12_md <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/meta_us_12_md.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
meta_us_12_md <- meta_us_12_md %>%
  rename(Robustness = certainty) %>%
  mutate(Robustness = case_when(
    Robustness == "High" ~ "representative of over 85% of the counties",
    Robustness == "Low" ~ "representative of under 85% of the counties"
  ))




merged_data <- merge(meta_us_12_md, ARDtp, by = c("Extreme", "Type"))
summary(merged_data)
merged_data$ARD <- (merged_data$mortality_rate) * ((merged_data$IRR - 1) / merged_data$IRR)
merged_data$ARD_L <- (merged_data$mortality_rate) * ((merged_data$IRR_L - 1) / merged_data$IRR_L)
merged_data$ARD_U <- (merged_data$mortality_rate) * ((merged_data$IRR_U - 1) / merged_data$IRR_U)


merged_data$group2 <- paste(merged_data$Extreme, merged_data$Duration, sep = "")
merged_data$Duration <- as.character(merged_data$Duration)

merged_data$group2 <- factor(merged_data$group2,      # Reordering group factor levels
                             levels = c("M2SDWrs1","S2EDWrs1","S2EDImp1","M2SDImp1","M2SDWrs6","S2EDWrs6","S2EDImp6","M2SDImp6","M2SDWrs12","S2EDWrs12","S2EDImp12","M2SDImp12"))

merged_data$Type <- factor(merged_data$Type,      # Reordering group factor levels
                           levels = c("Firearm","NonFirearm"))

colnames(merged_data)[1]<- "Drought_Severity"
merged_data$Drought_Severity[merged_data$Drought_Severity=="M2SDImp"]<-"Improving M2SD"
merged_data$Drought_Severity[merged_data$Drought_Severity=="S2EDImp"]<-"Improving S2ED"
merged_data$Drought_Severity[merged_data$Drought_Severity=="M2SDWrs"]<-"Worsening M2SD"
merged_data$Drought_Severity[merged_data$Drought_Severity=="S2EDWrs"]<-"Worsening S2ED"

merged_data$Drought_Severity <- factor(merged_data$Drought_Severity,      # Reordering group factor levels
                                       levels = c("Worsening M2SD", "Worsening S2ED","Improving S2ED","Improving M2SD"))

data_IRR <- merged_data %>%
  select(Type, Drought_Severity, estimate,se,pval,ci.lb,ci.ub, Duration,Robustness, group2, Var, IRR, IRR_L, IRR_U) %>%
  rename(Metric = IRR, Metric_L = IRR_L, Metric_U = IRR_U) %>%
  mutate(Measure = "IRR")

# Transforming for ARD
data_ARD <- merged_data %>%
  select(Type, Drought_Severity, estimate,se,pval,ci.lb,ci.ub, Duration,Robustness, group2, Var,  ARD, ARD_L, ARD_U) %>%
  rename(Metric = ARD, Metric_L = ARD_L, Metric_U = ARD_U) %>%
  mutate(Measure = "ARD")

# Combining the two datasets
final_data <- bind_rows(data_IRR, data_ARD)

final_data$Measure <- factor(final_data$Measure, levels = c("IRR", "ARD"))
dummy2 <- data.frame(Measure = c("IRR","ARD"), Z = c(1,0))

pd <- position_dodge(0.9)

################# Testing
P <- final_data %>%
  mutate(
    Duration = fct_relevel(Duration, "12"),
    Type = recode(Type, "NonFirearm" = "Nonfirearm")  # Change label for Type
  ) %>%
  ggplot(aes(x = Type, y = Metric, shape = Drought_Severity, group = group2, colour = Robustness)) +
  geom_errorbar(aes(ymin = Metric_L, ymax = Metric_U), colour = "black", width = 0.5, position = pd, size = 1.2) + 
  geom_point(position = pd, size = 7) +  
  scale_shape_manual(values = c(16, 15, 17, 18)) + 
  theme_bw() +
  scale_colour_manual(values = c("black", "darkgrey")) +
  labs(shape = "Drought Severity") +
  guides(colour = FALSE) +  # This will remove the Robustness legend
  theme(
    axis.text.x = element_text(size = 16, face = "bold"),
    axis.text.y = element_text(size = 16, face = "bold"),
    axis.title.x = element_text(size = 20, face = "bold"),
    axis.title.y = element_text(size = 20, face = "bold"),
    legend.title = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

# Recreate the plot with the updated data and facet_grid
P2 <- P + facet_grid(reorder(Measure, Measure) ~ ., scales = "free_y") + 
  geom_hline(data = dummy2, aes(yintercept = Z), linetype = "dashed", color = "red", size = 2) +
  theme(strip.text = element_blank()) +  # Remove facet titles
  guides(shape = guide_legend(title = "Drought Severity", ncol = 1, order = 1)) +
  theme(legend.position = "right") +  # Move legend to the right
  theme(axis.title.x = element_blank())

# Add distinct y-axis titles (axis labels) for each facet
p3 <- P2 + labs(
  y = "Absolute Risk Difference (ARD)" ~ "                                  " ~ "Incidence Rate Ratio (IRR)"
)

# Increase font size and make bold for the y-axis labels
p3 <- p3 + theme(axis.title.y = element_text(size = 16, face = "bold"))

# Display the plot
p3
################
ggsave(filename ="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/Figure2.png",dpi = 300,plot = p3)
ggsave(filename ="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/Figure2p.png",dpi = 600,plot = p3)

############################################################################################. Now stratification

ARD <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/ARD.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)
meta_strat <- read.csv(file="/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/meta_strat.csv", header=TRUE, sep=",", stringsAsFactors=FALSE)

ARDstrt <- ARD[!(ARD$Var=="Total Pop"),]
colnames(ARDstrt)
#[1] "Extreme_Class_12m" "total_deaths"      "total_population"  "mortality_rate"    "Type"              "Var"               "Extreme"    
unique(ARDstrt$Var)
ARDstrt
colnames(meta_strat)
unique(meta_strat$Covariate)
meta_strat <- meta_strat[!(meta_strat$Covariate=="Race_1"),]
meta_strat <- meta_strat[!(meta_strat$Covariate=="Race_2"),]

#[1] "estimate"  "se"        "zval"      "pval"      "ci.lb"     "ci.ub"     "Extreme"   "Type"      "Duration"  "nrm"       "ntot"      "IRR"       "IRR_L"     "IRR_U"     "Covariate"
#[16] "Group"     "prcnt"     "certainty"

# make the covariate and Var the same before merging and merge based on type, extreme and covariate and then plot
ARDstrt$Type <- ifelse(ARDstrt$Type == "NonFirearm", "Non_Firearm", ARDstrt$Type)
ARDstrt$Var <- ifelse(ARDstrt$Var == "Urbanicity_metro", "urb_metro", ARDstrt$Var)
ARDstrt$Var <- ifelse(ARDstrt$Var == "Urbanicity_nonmetro", "urb_nonmetro", ARDstrt$Var)


meta_strat <- meta_strat %>%
  rename(Robustness = certainty) %>%
  mutate(Robustness = case_when(
    Robustness == "High" ~ "representative of over 85% of the counties",
    Robustness == "Low" ~ "representative of under 85% of the counties"
  ))

merged_data3 <- ARDstrt %>%
  left_join(meta_strat, by = c("Type" = "Type", "Extreme" = "Extreme", "Var" = "Covariate"))

summary(merged_data3)
merged_data3$ARD <- (merged_data3$mortality_rate) * ((merged_data3$IRR - 1) / merged_data3$IRR)
merged_data3$ARD_L <- (merged_data3$mortality_rate) * ((merged_data3$IRR_L - 1) / merged_data3$IRR_L)
merged_data3$ARD_U <- (merged_data3$mortality_rate) * ((merged_data3$IRR_U - 1) / merged_data3$IRR_U)

merged_data3$Var[merged_data3$Var=="Age_1"]<- "20-64"
merged_data3$Var[merged_data3$Var=="Age_2"]<- ">65"
#merged_data3$Var[merged_data3$Var=="Race_1"]<- "White"
#merged_data3$Var[merged_data3$Var=="Race_2"]<- "Non-White"
merged_data3$Var[merged_data3$Var=="Sex_M"]<- "Male"
merged_data3$Var[merged_data3$Var=="Sex_F"]<- "Female"
merged_data3$Var[merged_data3$Var=="urb_metro"]<- "Metro"
merged_data3$Var[merged_data3$Var=="urb_nonmetro"]<- "N_Metro"


merged_data3$Var <- factor(merged_data3$Var,      # Reordering group factor levels
                           levels = c("20-64", ">65", "Male", "Female", "Metro", "N_Metro"))

merged_data3$Type <- factor(merged_data3$Type,      # Reordering group factor levels
                            levels = c("Firearm","Non_Firearm"))


# merged_data3$Duration <- as.character(meta_strat$Duration)
# meta_strat$Group <- factor(meta_strat$Group,      # Reordering group factor levels
#                            levels = c("Age","Sex","Race","Urbanicity"))

colnames(merged_data3)[7]<- "Drought_Severity"
merged_data3$Drought_Severity[merged_data3$Drought_Severity=="M2SDImp"]<-"Improving M2SD"
merged_data3$Drought_Severity[merged_data3$Drought_Severity=="S2EDImp"]<-"Improving S2ED"
merged_data3$Drought_Severity[merged_data3$Drought_Severity=="M2SDWrs"]<-"Worsening M2SD"
merged_data3$Drought_Severity[merged_data3$Drought_Severity=="S2EDWrs"]<-"Worsening S2ED"

merged_data3$Drought_Severity <- factor(merged_data3$Drought_Severity,      # Reordering group factor levels
                                        levels = c("Worsening M2SD", "Worsening S2ED","Improving S2ED","Improving M2SD"))
merged_data3$Robustness <- factor(merged_data3$Robustness,      # Reordering group factor levels
                                  levels = c("representative of over 85% of the counties", "representative of under 85% of the counties",""))

data_IRR <- merged_data3 %>%
  select(Type, Drought_Severity, estimate,se,pval,ci.lb,ci.ub, Duration,Robustness, Var, IRR, IRR_L, IRR_U) %>%
  rename(Metric = IRR, Metric_L = IRR_L, Metric_U = IRR_U) %>%
  mutate(Measure = "IRR")

data_ARD <- merged_data3 %>%
  select(Type, Drought_Severity, estimate,se,pval,ci.lb,ci.ub, Duration,Robustness, Var,  ARD, ARD_L, ARD_U) %>%
  rename(Metric = ARD, Metric_L = ARD_L, Metric_U = ARD_U) %>%
  mutate(Measure = "ARD")

final_data2 <- bind_rows(data_IRR, data_ARD)

final_data2$Measure <- factor(final_data2$Measure, levels = c("IRR","ARD"))
dummy2 <- data.frame(Measure = c("IRR","ARD"), Z = c(1,0))

final_data2 <- na.omit(final_data2)


pd <- position_dodge(0.9)

library(ggplot2)

P <- final_data2 %>%
  mutate(
    Duration = as.factor(Duration),  # Convert Duration to a factor
    Duration = fct_relevel(Duration, "12"),
    Type = recode(Type, "Non_Firearm" = "Nonfirearm")  # Change label for Type
  ) %>%
  ggplot(aes(x = Var, y = Metric, shape = Drought_Severity, group = Drought_Severity, colour = Robustness)) +
  geom_errorbar(aes(ymin = Metric_L, ymax = Metric_U), colour = "black", width = 0.5, position = pd, linewidth = 0.8) +
  geom_point(position = pd, size = 4.0) +
  scale_colour_manual(values = c("black", "grey", "white")) +
  labs(shape = "Drought Severity") +
  scale_shape_manual(values = c(16, 15, 17, 18)) +
  theme_bw() +
  theme(
    axis.text.x = element_text(size = 20, angle = 90, vjust = 0.2),  # Increase axis label size
    axis.text.y = element_text(size = 20),  # Increase axis label size
    axis.title = element_text(size = 22),  # Increase axis title size
    legend.title = element_text(size = 18)  # Increase legend title size
  ) +
  guides(colour = FALSE)  # This will remove the Robustness legend

P2 <- P +
  facet_grid(reorder(Measure, Measure) ~ Type,  scales = "free_y") +
  geom_hline(data = dummy2, aes(yintercept = Z), linetype = "dashed", color = "red", size = 1.2) +
  theme(
    strip.text = element_text(size = 18, face = "bold"),  # Increase facet title size
    legend.text = element_text(size = 16)  # Increase legend text size
  ) +
  guides(
    shape = guide_legend(title = "Drought Severity", ncol = 1, order = 1)
  ) +
  theme(
    legend.position = "right",  # Move legend to the right
    axis.title.x = element_blank()  # Remove x-axis title
  )

p3 <- P2 + labs(y = "Absolute Risk Difference                     Incidence Rate Ratio")

# Display the plot
p3


ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/Figure3.png",dpi = 300)
ggsave("/Users/mohamma6/Desktop/Research UAB/Drought and Suicide Manuscript/Data/plots_Aug/Figure3p.png",dpi = 600)






