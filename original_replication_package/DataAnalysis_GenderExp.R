# R Script for Replicaiton
# The Hijab Penalty: Feminist Backlash to Muslim Immigrants
# American Journal of Political Science
# Donghyun Danny Choi, Mathias Poertner, and Nicholas Sambanis 
# This Version: February 27, 2021


# Following packages are available on CRAN library and can be installed with the command 
# install.packages("packagename")
library(readstata13)
library(stargazer)
library(estimatr)
library(ggplot2)
library(tidyverse)
library(dplyr)
library(readr)
library(lubridate)
library(lfe)
library(kableExtra)
library(qualtRics)

##### Install IATGEN package for analysis of IAT data
# 1. First, install following packages by uncommenting the two following lines
# install.packages("devtools")
# install.packages("stringr")

# 2. Install IATGEN package by running the following line of code
# devtools::install_github("iatgen/iatgen")

# 3. Load iatgen package
library(iatgen)


# Set working directory to the folder on user computer where the replication
# files have been saved
setwd("")




##########################################
#### I. Data Cleaning and Preparation ####
##########################################


##### 1. Creating Analysis Data Set #####

# Importing main experimental data set with outcome
phonecall <- read.csv(file="mainoutcome.csv")

# Order the outcome variable based on unique ID and Q29 (whether the iteration was aborted and had a rerun)
phonecall <- phonecall[order(phonecall$uniqueID, phonecall$Q29), ]

# Delete aborted iterations and only retain reruns
phonecall <- phonecall %>%
  group_by(uniqueID) %>%
  top_n(-1, wt=RecordedDate)


# Importing the randomization key with experimental conditions and uniqueIDs for iteration
p1 <- read.csv(file="phonecall1.csv")
p2 <- read.csv(file="phonecall2.csv")
p3 <- read.csv(file="phonecall3.csv")
p4 <- read.csv(file="phonecall4.csv")
p5 <- read.csv(file="phonecall5.csv")
p6 <- read.csv(file="phonecall6.csv")

# Binding the full randomization matrix for phonecall experiment
randphone <- rbind(p1, p2, p3, p4, p5, p6)

# Subset the randomization matrix for relevant information
myvarsp   <- c("uniqueID", "trtype", "ethnicity", "religion", "attitude")
randphone <- randphone[myvarsp]


# Now merge the outcome data with the randomization matrix
phonecall <- merge(phonecall, randphone, by="uniqueID", all.x=TRUE)    

# There is no funkiness with the merge (N stays the same)


# verify that there are no duplicate values in the outcome data 
# by checking the length of unique uniqueIDs and the nrows in data
nrow(phonecall)                    
length(unique(phonecall$uniqueID)) 
phonecall$uniqueID[duplicated(phonecall$uniqueID)]



##### 2. Coding Covariates for Analysis #####

# Coding/formatting time of iteration
phonecall$etime <- mdy_hm(phonecall$EndDate)
phonecall$etime <- phonecall$etime + hours(6) # time zone adjustment
# Coding times when train stations are likely more crowded
phonecall$rush  <- ifelse(hour(phonecall$etime) < 10 | hour(phonecall$etime)>15, 1, 0)


# Coding the iteration-level outcome: binary variable for any bystander helped
phonecall$anyhelp <- ifelse(phonecall$thelp_1=="Helped" | 
                            phonecall$thelp_2=="Helped" |
                            phonecall$thelp_3=="Helped" |
                            phonecall$thelp_4=="Helped" | 
                            phonecall$thelp_5=="Helped", 1, 0)

table(phonecall$anyhelp)

# Coding the iteration-level outcome: binary variable for whether any woman helped
phonecall$womenhelp <- ifelse((phonecall$thelp_1=="Helped" & phonecall$charac.1_1=="F") |
                              (phonecall$thelp_2=="Helped" & phonecall$charac.1_2=="F") |
                              (phonecall$thelp_3=="Helped" & phonecall$charac.1_3=="F") |
                              (phonecall$thelp_4=="Helped" & phonecall$charac.1_4=="F") | 
                              (phonecall$thelp_5=="Helped" & phonecall$charac.1_5=="F"), 1, 0)

table(phonecall$womenhelp)

# Coding the iteration-level outcome: binary variable for whether any man helped
phonecall$menhelp <- ifelse((phonecall$thelp_1=="Helped" & phonecall$charac.1_1=="M") |
                            (phonecall$thelp_2=="Helped" & phonecall$charac.1_2=="M") |
                            (phonecall$thelp_3=="Helped" & phonecall$charac.1_3=="M") |
                            (phonecall$thelp_4=="Helped" & phonecall$charac.1_4=="M") | 
                            (phonecall$thelp_5=="Helped" & phonecall$charac.1_5=="M"), 1, 0)

table(phonecall$menhelp)


# Clearing out bystander characteristics for those the outcome was not coded
phonecall$charac.1_1[phonecall$thelp_1==""] <- NA
phonecall$charac.1_2[phonecall$thelp_2==""] <- NA
phonecall$charac.1_3[phonecall$thelp_3==""] <- NA
phonecall$charac.1_4[phonecall$thelp_4==""] <- NA
phonecall$charac.1_5[phonecall$thelp_5==""] <- NA

phonecall$charac.2_1[phonecall$thelp_1==""] <- NA
phonecall$charac.2_2[phonecall$thelp_2==""] <- NA
phonecall$charac.2_3[phonecall$thelp_3==""] <- NA
phonecall$charac.2_4[phonecall$thelp_4==""] <- NA
phonecall$charac.2_5[phonecall$thelp_5==""] <- NA

phonecall$charac.3_1[phonecall$thelp_1==""] <- NA
phonecall$charac.3_2[phonecall$thelp_2==""] <- NA
phonecall$charac.3_3[phonecall$thelp_3==""] <- NA
phonecall$charac.3_4[phonecall$thelp_4==""] <- NA
phonecall$charac.3_5[phonecall$thelp_5==""] <- NA

phonecall$charac.4_1[phonecall$thelp_1==""] <- NA
phonecall$charac.4_2[phonecall$thelp_2==""] <- NA
phonecall$charac.4_3[phonecall$thelp_3==""] <- NA
phonecall$charac.4_4[phonecall$thelp_4==""] <- NA
phonecall$charac.4_5[phonecall$thelp_5==""] <- NA

# Coding count variables at the iteration level
# count: number of bystanders who helped
phonecall$counthelp <- apply(phonecall, 1, function(x) length(which(x=="Helped")))
class(phonecall$counthelp)
hist(phonecall$counthelp)

# count: number of female bystanders
library(plyr)
phonecall$women <- apply(phonecall, 1, function(x) length(which(x=="F")))
hist(phonecall$women)

phonecall$women <- ifelse((phonecall$thelp_1=="Walked away" | phonecall$thelp_1=="Wheelchair etc.") & phonecall$charac.1_1=="F", phonecall$women-1, phonecall$women)
phonecall$women <- ifelse((phonecall$thelp_2=="Walked away" | phonecall$thelp_2=="Wheelchair etc.") & phonecall$charac.1_2=="F", phonecall$women-1, phonecall$women)
phonecall$women <- ifelse((phonecall$thelp_3=="Walked away" | phonecall$thelp_3=="Wheelchair etc.") & phonecall$charac.1_3=="F", phonecall$women-1, phonecall$women)
phonecall$women <- ifelse((phonecall$thelp_4=="Walked away" | phonecall$thelp_4=="Wheelchair etc.") & phonecall$charac.1_4=="F", phonecall$women-1, phonecall$women)
phonecall$women <- ifelse((phonecall$thelp_5=="Walked away" | phonecall$thelp_5=="Wheelchair etc.") & phonecall$charac.1_5=="F", phonecall$women-1, phonecall$women)

# count: number of bystanders with headphones
phonecall$hpcount <- ifelse(phonecall$charac.2_1=="Y", 1, 0)
phonecall$hpcount <- ifelse(phonecall$charac.2_2=="Y", phonecall$hpcount+1, phonecall$hpcount)
phonecall$hpcount <- ifelse(phonecall$charac.2_3=="Y", phonecall$hpcount+1, phonecall$hpcount)
phonecall$hpcount <- ifelse(phonecall$charac.2_4=="Y", phonecall$hpcount+1, phonecall$hpcount)
phonecall$hpcount <- ifelse(phonecall$charac.2_5=="Y", phonecall$hpcount+1, phonecall$hpcount)
hist(phonecall$hpcount)

# count: number of bystanders that are perceived to be non-natives
phonecall$immcount <- ifelse(phonecall$charac.3_1=="Y", 1, 0)
phonecall$immcount <- ifelse(phonecall$charac.3_2=="Y", phonecall$immcount+1, phonecall$immcount)
phonecall$immcount <- ifelse(phonecall$charac.3_3=="Y", phonecall$immcount+1, phonecall$immcount)
phonecall$immcount <- ifelse(phonecall$charac.3_4=="Y", phonecall$immcount+1, phonecall$immcount)
phonecall$immcount <- ifelse(phonecall$charac.3_5=="Y", phonecall$immcount+1, phonecall$immcount)
hist(phonecall$immcount)

# count: number of bystanders perceived to be less than 30 years old
phonecall$youngcount <- ifelse(phonecall$charac.4_1=="<30", 1, 0)
phonecall$youngcount <- ifelse(phonecall$charac.4_2=="<30", phonecall$youngcount+1, phonecall$youngcount)
phonecall$youngcount <- ifelse(phonecall$charac.4_3=="<30", phonecall$youngcount+1, phonecall$youngcount)
phonecall$youngcount <- ifelse(phonecall$charac.4_4=="<30", phonecall$youngcount+1, phonecall$youngcount)
phonecall$youngcount <- ifelse(phonecall$charac.4_5=="<30", phonecall$youngcount+1, phonecall$youngcount)
hist(phonecall$youngcount)

# Coding team numbers
phonecall$team[phonecall$uniqueID>1000 & phonecall$uniqueID<2000] <- 1
phonecall$team[phonecall$uniqueID>2000 & phonecall$uniqueID<3000] <- 2
phonecall$team[phonecall$uniqueID>3000 & phonecall$uniqueID<4000] <- 3
phonecall$team[phonecall$uniqueID>4000 & phonecall$uniqueID<5000] <- 4
phonecall$team[phonecall$uniqueID>5000 & phonecall$uniqueID<6000] <- 5
phonecall$team[phonecall$uniqueID>6000 & phonecall$uniqueID<7000] <- 6

# Coding region
phonecall$region <- NA
phonecall$region <- ifelse(phonecall$team=="1" | phonecall$team=="2" | phonecall$team=="3" | phonecall$team=="4" , 1, 2)
table(phonecall$region)

west <- phonecall[which(phonecall$region==1), ]
east <- phonecall[which(phonecall$region==2), ]


# bystandernew substract bystanders who walked away / or were in a wheelchair
phonecall$waway <- apply(phonecall, 1, function(x) length(which(x=="Walked away")))
phonecall$wheel <- apply(phonecall, 1, function(x) length(which(x=="Wheelchair etc.")))

phonecall$unable <- phonecall$waway + phonecall$wheel
hist(phonecall$unable)


# count: number of bystanders who were in the iteration
phonecall$valid <- apply(phonecall, 1, function(x) length(which(x=="Helped" | x=="Did Not Help" | 
                                                                x== "Walked away" | x== "Wheelchair etc.")))
phonecall$bystandervalid <- phonecall$valid - phonecall$unable


# proportion: women who helped / total bystanders
phonecall$femprop <- phonecall$women/phonecall$bystander

# proportion: bystanders who helped / total valid bystanders
phonecall$pcthelp <- phonecall$counthelp/phonecall$bystandervalid

# coding scene gender composition 
phonecall$composition <- NA
phonecall$composition[phonecall$bystandervalid==phonecall$women] <- 1 #women only
phonecall$composition[phonecall$women==0] <- 0 # men only
phonecall$composition[phonecall$women > 0 & phonecall$women<phonecall$bystandervalid] <- 2
hist(phonecall$composition)

# coding total number of men
phonecall$men <- phonecall$bystandervalid - phonecall$women
hist(phonecall$men)


##### 3. Coding Experimental Treatment Conditions and Comparisons #####

### Discrimination Effects ###

# H1: Immigrant vs native
phonecall$h1[phonecall$trtype==1 | phonecall$trtype==2 | phonecall$trtype==3] <- 1
phonecall$h1[phonecall$trtype==4 | phonecall$trtype==5 | phonecall$trtype==6] <- 1
phonecall$h1[phonecall$trtype==7 | phonecall$trtype==8 | phonecall$trtype==9] <- 0

# H1A: Immigrant vs native, progressive
phonecall$h1a[phonecall$trtype==1 | phonecall$trtype==4] <- 1
phonecall$h1a[phonecall$trtype==7 ] <- 0

# H1B: Immigrant vs native, regressive
phonecall$h1b[phonecall$trtype==2 | phonecall$trtype==5] <- 1
phonecall$h1b[phonecall$trtype==8 ] <- 0

# H1C: Immigrant vs native, neutral
phonecall$h1c[phonecall$trtype==3 | phonecall$trtype==6] <- 1
phonecall$h1c[phonecall$trtype==9 ] <- 0

# H2: Hijab vs native
phonecall$h2[phonecall$trtype==1 | phonecall$trtype==2 | phonecall$trtype==3] <- 1
phonecall$h2[phonecall$trtype==7 | phonecall$trtype==8 | phonecall$trtype==9] <- 0

# H2A: Hijab vs native, progressive
phonecall$h2a[phonecall$trtype==1] <- 1
phonecall$h2a[phonecall$trtype==7] <- 0

# H2B: Hijab vs native, regressive
phonecall$h2b[phonecall$trtype==2] <- 1
phonecall$h2b[phonecall$trtype==8] <- 0

# H2C: Hijab vs native, neutral
phonecall$h2c[phonecall$trtype==3] <- 1
phonecall$h2c[phonecall$trtype==9] <- 0

# H3: Hijab vs no hijab
phonecall$h3[phonecall$trtype==1 | phonecall$trtype==2 | phonecall$trtype==3] <- 1
phonecall$h3[phonecall$trtype==4 | phonecall$trtype==5 | phonecall$trtype==6] <- 0

# H3A: Hijab vs no hijab, progressive
phonecall$h3a[phonecall$trtype==1] <- 1
phonecall$h3a[phonecall$trtype==4] <- 0

# H3B: Hijab vs no hijab, regressive
phonecall$h3b[phonecall$trtype==2] <- 1
phonecall$h3b[phonecall$trtype==5] <- 0

# H3C: Hijab vs no hijab, neutral
phonecall$h3c[phonecall$trtype==3] <- 1
phonecall$h3c[phonecall$trtype==6] <- 0

# H4: No hijab vs native
phonecall$h4[phonecall$trtype==4 | phonecall$trtype==5 | phonecall$trtype==6] <- 1
phonecall$h4[phonecall$trtype==7 | phonecall$trtype==8 | phonecall$trtype==9] <- 0


### Message Effects ###

# H5: progressive vs neutral
phonecall$h5[phonecall$trtype==1 | phonecall$trtype==4 | phonecall$trtype==7] <- 1
phonecall$h5[phonecall$trtype==3 | phonecall$trtype==6 | phonecall$trtype==9] <- 0

# H5A: progressive vs neutral, hijab
phonecall$h5a[phonecall$trtype==1] <- 1
phonecall$h5a[phonecall$trtype==3] <- 0

# H5B: progressive vs neutral, no hijab
phonecall$h5b[phonecall$trtype==4] <- 1
phonecall$h5b[phonecall$trtype==6] <- 0

# H5C: progressive vs. neutral, native
phonecall$h5c[phonecall$trtype==7] <- 1
phonecall$h5c[phonecall$trtype==9] <- 0

# H6: progressive vs regressive
phonecall$h6[phonecall$trtype==1 | phonecall$trtype==4 | phonecall$trtype==7] <- 1
phonecall$h6[phonecall$trtype==2 | phonecall$trtype==5 | phonecall$trtype==8] <- 0

# H6A: progressive vs regressive, hijab
phonecall$h6a[phonecall$trtype==1] <- 1
phonecall$h6a[phonecall$trtype==2] <- 0

# H6B: progressive vs regressive, no hijab
phonecall$h6b[phonecall$trtype==4] <- 1
phonecall$h6b[phonecall$trtype==5] <- 0

# H6C: progressive vs regressive, native
phonecall$h6c[phonecall$trtype==7] <- 1
phonecall$h6c[phonecall$trtype==8] <- 0

# H7: regressive vs neutral
phonecall$h7[phonecall$trtype==2 | phonecall$trtype==5 | phonecall$trtype==8] <- 1
phonecall$h7[phonecall$trtype==3 | phonecall$trtype==6 | phonecall$trtype==9] <- 0

# H7A: regressive vs neutral, hijab
phonecall$h7a[phonecall$trtype==2] <- 1
phonecall$h7a[phonecall$trtype==3] <- 0

# H7B: regressive vs neutral, no hijab
phonecall$h7b[phonecall$trtype==5] <- 1
phonecall$h7b[phonecall$trtype==6] <- 0

# H7C: regressive vs neutral, native
phonecall$h7c[phonecall$trtype==8] <- 1
phonecall$h7c[phonecall$trtype==9] <- 0


### Offsetting Effects ###

# H8A: progressive immigrant vs neutral native
phonecall$h8a[phonecall$trtype==1 | phonecall$trtype==4] <- 1
phonecall$h8a[phonecall$trtype==9] <- 0

# H8B: progressive immigrant vs regressive native
phonecall$h8b[phonecall$trtype==1 | phonecall$trtype==4] <- 1
phonecall$h8b[phonecall$trtype==8] <- 0


# H9A: progressive hijab vs neutral native
phonecall$h9a[phonecall$trtype==1] <- 1
phonecall$h9a[phonecall$trtype==9] <- 0

# H9B: progressive hijab vs regressive native
phonecall$h9b[phonecall$trtype==1] <- 1
phonecall$h9b[phonecall$trtype==8] <- 0


##### 4. Preparing individual bystander level data set #####
library(plyr)
phonelong <- reshape(data = phonecall,
                     idvar = "uniqueID",
                     varying = c("charac.1_1", "charac.1_2", "charac.1_3", "charac.1_4", "charac.1_5",
                                 "charac.2_1", "charac.2_2", "charac.2_3", "charac.2_4", "charac.2_5",
                                 "charac.3_1", "charac.3_2", "charac.3_3", "charac.3_4", "charac.3_5",
                                 "charac.4_1", "charac.4_2", "charac.4_3", "charac.4_4", "charac.4_5",
                                 "thelp_1", "thelp_2", "thelp_3", "thelp_4", "thelp_5"),
                     sep = "_",
                     timevar = "person",
                     times = c(1,2,3,4,5),
                     new.row.names= 1:20000,
                     direction = "long")

phonelong <- phonelong[order(phonelong$uniqueID, phonelong$person), ]

# coding outcomes at the individual level
phonelong$indhelp[phonelong$thelp=="Helped"] <- 1
phonelong$indhelp[phonelong$thelp=="Did Not Help"] <- 0
phonelong$indhelp[phonelong$thelp=="Walked away"] <- NA
phonelong$indhelp[phonelong$thelp=="Wheelchair etc."] <- NA
phonelong$female[phonelong$charac.1=="F"] <- 1
phonelong$female[phonelong$charac.1=="M"] <- 0

# characteristics
phonelong$charac.2[phonelong$charac.2==""] <- NA
phonelong$charac.3[phonelong$charac.3==""] <- NA
phonelong$charac.4[phonelong$charac.4==""] <- NA

phonelong$earphones <- ifelse(phonelong$charac.2=="Y", 1, 0)
phonelong$native <- ifelse(phonelong$charac.3=="N", 1, 0)
phonelong$below30   <- ifelse(phonelong$charac.4=="<30", 1, 0)

# clearing out observations in which the outcome is walked away or wheelchair
phonelong$female[phonelong$thelp=="Walked away"] <- NA
phonelong$female[phonelong$thelp=="Wheelchair etc."] <- NA
phonelong$charac.2[phonelong$thelp=="Walked away"] <- NA
phonelong$charac.2[phonelong$thelp=="Wheelchair etc."] <- NA
phonelong$charac.3[phonelong$thelp=="Walked away"] <- NA
phonelong$charac.3[phonelong$thelp=="Wheelchair etc."] <- NA
phonelong$charac.3[phonelong$thelp=="Walked away"] <- NA
phonelong$charac.3[phonelong$thelp=="Wheelchair etc."] <- NA


##### 5. Merging survey data to outcome data #####
survey  <- read.csv(file="postsurvey.csv")
survey <- survey[order(survey$uniqueID), ]

survey$uniqueID <- as.character(survey$uniqueID)
survey$uniqueID <- as.numeric(survey$uniqueID)

survey$person1[survey$person=="A"] <- 1 
survey$person1[survey$person=="B"] <- 2 
survey$person1[survey$person=="C"] <- 3 
survey$person1[survey$person=="D"] <- 4 
survey$person1[survey$person=="E"] <- 5 

survey <- survey[,!(names(survey) %in% c("person"))]
colnames(survey)[colnames(survey)=="person1"] <- "person"

# merge on to individual level data set
merged <- merge(phonelong, survey, by=c("uniqueID", "person"), all.x=TRUE)


##########################################################
#### II. Analysis: Main Manuscript Figures and Tables ####
##########################################################

##### Figure 1, Figure 2, and Table 1 #####

# Not created through code


##### Figure 3: Map of study sites #####
# Load packages
library(ggmap)
library(maptools)
library(sp)
library(rgdal)
library(rgeos)
library(plyr)

# Load list and GPS location of field study sites
stat_west <- read.csv(file="StationList_west.csv")
stat_east <- read.csv(file="StationList_east.csv")

ogrListLayers("DEU_adm1.shp") #will show you available layers for the above dataset
germany<- readOGR("DEU_adm1.shp", layer="DEU_adm1")
germany@data$id <- rownames(germany@data)
germany.points <- fortify(germany, region="id")
germany.df <- join(germany.points, germany@data, by="id")

# Coding states where field study was implemented
germany.df$states <- 0
germany.df$states[germany.df$NAME_1=="Nordrhein-Westfalen"] <-1
germany.df$states[germany.df$NAME_1=="Sachsen"] <-1
germany.df$states[germany.df$NAME_1=="Niedersachsen"] <-1

# Plotting map with station locations
map <- ggplot() +
  geom_polygon(data = germany.df,
               aes(x = long, y = lat, group = group),
               color = 'grey', fill = 'white', size = 0.2, alpha=0.8) +
  geom_polygon(data = germany.df, aes(x = long, y = lat, fill=factor(states), alpha=0.2, group = group))+
  theme_minimal() +
  theme(axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks.y=element_blank(),
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        legend.title = element_blank(),
        legend.text = element_blank(),
        plot.title = element_blank())

map <- map + geom_point(aes(x=longitude, y=latitude), data=stat_west, size=1, color="black", alpha=0.5)
map <- map + geom_point(aes(x=longitude, y=latitude), data=stat_east, size=1, color="black", alpha=0.5)
map <- map + geom_point(aes(x=longitude, y=latitude), data=stat_west, size=2.5, color="black", alpha=0.5)
map <- map + geom_point(aes(x=longitude, y=latitude), data=stat_east, size=2.5, color="black", alpha=0.5)
map <- map + theme(legend.position="none")

print(map)


# Plotting map with station locations
map <- ggplot() +
  geom_polygon(data = germany.df,
               aes(x = long, y = lat, group = group),
               color = 'grey', fill = 'white', size = 0.2, alpha=0.8) +
  geom_polygon(data = germany.df, aes(x = long, y = lat, fill=factor(states), alpha=0.2, group = group))+
  theme_minimal() +
  scale_fill_manual(values=c("white", "grey40")) +
  theme(axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks.y=element_blank(),
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        legend.title = element_blank(),
        legend.text = element_blank(),
        plot.title = element_blank())

map <- map + geom_point(aes(x=longitude, y=latitude), data=stat_west, size=1, color="black", alpha=0.5)
map <- map + geom_point(aes(x=longitude, y=latitude), data=stat_east, size=1, color="black", alpha=0.5)
map <- map + geom_point(aes(x=longitude, y=latitude), data=stat_west, size=2.5, color="black", alpha=0.5)
map <- map + geom_point(aes(x=longitude, y=latitude), data=stat_east, size=2.5, color="black", alpha=0.5)
map <- map + theme(legend.position="none")

print(map)




##### Figure 4: Parochialism in the level of assistance offered to strangers #####
phonecall$omnidist[phonecall$trtype==1 | phonecall$trtype==2 | phonecall$trtype==3] <- 3 # hijab conditions
phonecall$omnidist[phonecall$trtype==4 | phonecall$trtype==5 | phonecall$trtype==6] <- 2 # no hijab conditions
phonecall$omnidist[phonecall$trtype==7 | phonecall$trtype==8 | phonecall$trtype==9] <- 1 # native conditions

summary(lm(anyhelp ~ h2, data=phonecall))
summary(lm(anyhelp ~ h4, data=phonecall))
summary(lm(anyhelp ~ h3, data=phonecall))

disttest <- Rmisc::summarySE(phonecall, measurevar="anyhelp", groupvars=c("omnidist"))
disttest <- disttest[which(disttest$omnidist==1 | disttest$omnidist==2 | disttest$omnidist==3), ]

disttest$point <- sprintf(disttest$anyhelp*100, fmt = '%#.2f')

interval1 <- -qnorm((1-0.90)/2)  # 90% multiplier
interval2 <- -qnorm((1-0.95)/2)  # 95% multiplier
mylabels <- c("(1)\nNative\nGerman\n(N=609)", "(2)\nImmigrant\n control\n(N=603)", "(3)\nImmigrant\nw/hijab\n(N=617)")


pd <- position_dodge(0.1)
pdf("distplot_iteration.pdf", width = 6, height = 5)
distplot <- ggplot(disttest, aes(x=factor(omnidist), y=100*anyhelp, fill=factor(omnidist))) +
  geom_bar(position=pd, stat="identity", width=0.45, alpha=0.9) +
  geom_errorbar(aes(ymin = 100*(anyhelp - se*interval2), ymax = 100*(anyhelp + se*interval2)),
                width = 0.1, position = position_dodge(width = 1/2)) +
  geom_text(aes(label = point), size = 4.0, vjust=-0.5, hjust = -0.4, nudge_x = 0.05) +
  ggtitle(" ") +
  xlab("") +
  ylab("Assistance Rates (%)") +
  ylim(0.0, 110) +
  scale_x_discrete(breaks=c("1", "2", "3"), labels=mylabels)+
  theme_minimal() +
  theme(axis.text.y=element_text(colour = "gray30", size=11), axis.ticks.y=element_blank()) +
  theme(axis.text.x=element_text(colour = "gray30", size=11), axis.ticks.x=element_line(colour="gray30"))
distplot<- distplot + geom_segment(aes(x=1, y=93, xend=1.2, yend=96), colour="gray") +
  geom_segment(aes(x=1.2, y=96, xend=1.8, yend=96), colour="gray") +
  geom_segment(aes(x=1.8, y=96, xend=2, yend=93), colour="gray")
distplot <- distplot + annotate("text", x=1.5, y=100, label="1.6%p (p=0.528)", size=3)
distplot<- distplot + geom_segment(aes(x=2, y=89, xend=2.2, yend=92), colour="gray") +
  geom_segment(aes(x=2.2, y=92, xend=2.8, yend=92), colour="gray") +
  geom_segment(aes(x=2.8, y=92, xend=3, yend=89), colour="gray")
distplot <- distplot + annotate("text", x=2.5, y=96, label="6.9%p (p=0.008)", size=3)
distplot<- distplot + geom_segment(aes(x=1, y=102, xend=1.2, yend=105), colour="gray") +
  geom_segment(aes(x=1.2, y=105, xend=2.8, yend=105), colour="gray") +
  geom_segment(aes(x=2.8, y=105, xend=3, yend=102), colour="gray")
distplot <- distplot + annotate("text", x=2, y=109, label="8.4%p (P=0.001)", size=3)
distplot <- distplot + scale_fill_manual(values=c("#0072B2","#FF6666", "#FF0000"))
distplot <- distplot + theme(legend.position="none")
print(distplot)
dev.off()

print(distplot)


pd <- position_dodge(0.1)
pdf("distplot_iteration_bw.pdf", width = 6, height = 5)
distplot <- ggplot(disttest, aes(x=factor(omnidist), y=100*anyhelp, fill=factor(omnidist))) +
  geom_bar(position=pd, stat="identity", width=0.45, alpha=0.9) +
  geom_errorbar(aes(ymin = 100*(anyhelp - se*interval2), ymax = 100*(anyhelp + se*interval2)),
                width = 0.1, position = position_dodge(width = 1/2)) +
  geom_text(aes(label = point), size = 4.0, vjust=-0.5, hjust = -0.4, nudge_x = 0.05) +
  ggtitle(" ") +
  xlab("") +
  ylab("Assistance Rates (%)") +
  ylim(0.0, 110) +
  scale_x_discrete(breaks=c("1", "2", "3"), labels=mylabels)+
  theme_minimal() +
  theme(axis.text.y=element_text(colour = "gray30", size=11), axis.ticks.y=element_blank()) +
  theme(axis.text.x=element_text(colour = "gray30", size=11), axis.ticks.x=element_line(colour="gray30"))
distplot<- distplot + geom_segment(aes(x=1, y=93, xend=1.2, yend=96), colour="gray") +
  geom_segment(aes(x=1.2, y=96, xend=1.8, yend=96), colour="gray") +
  geom_segment(aes(x=1.8, y=96, xend=2, yend=93), colour="gray")
distplot <- distplot + annotate("text", x=1.5, y=100, label="1.6%p (p=0.528)", size=3)
distplot<- distplot + geom_segment(aes(x=2, y=89, xend=2.2, yend=92), colour="gray") +
  geom_segment(aes(x=2.2, y=92, xend=2.8, yend=92), colour="gray") +
  geom_segment(aes(x=2.8, y=92, xend=3, yend=89), colour="gray")
distplot <- distplot + annotate("text", x=2.5, y=96, label="6.9%p (p=0.008)", size=3)
distplot<- distplot + geom_segment(aes(x=1, y=102, xend=1.2, yend=105), colour="gray") +
  geom_segment(aes(x=1.2, y=105, xend=2.8, yend=105), colour="gray") +
  geom_segment(aes(x=2.8, y=105, xend=3, yend=102), colour="gray")
distplot <- distplot + annotate("text", x=2, y=109, label="8.4%p (P=0.001)", size=3)
distplot <- distplot + scale_fill_grey()
distplot <- distplot + theme(legend.position="none")
print(distplot)
dev.off()

print(distplot)



##### Figure 5: Offsetting effects of progressive gender attitudes on discrimination
phonecall$offset[phonecall$trtype==7] <- 1 # native progressive
phonecall$offset[phonecall$trtype==9] <- 2 # native neutral
phonecall$offset[phonecall$trtype==8] <- 3 # native regressive
phonecall$offset[phonecall$trtype==1] <- 4 # hijab progressive
phonecall$offset[phonecall$trtype==3] <- 5 # hijab neutral
phonecall$offset[phonecall$trtype==2] <- 6 # hijab regressive

summary(lm(anyhelp~h6c, data=phonecall))
summary(lm(anyhelp~h2c, data=phonecall))
summary(lm(anyhelp~h6a, data=phonecall))


offtest <- Rmisc::summarySE(phonecall, measurevar="anyhelp", groupvars=c("offset"))
offtest <- offtest[which(offtest$offset>=1 & offtest$offset<=6), ]

offtest$point <- sprintf(offtest$anyhelp*100, fmt = '%#.2f')
interval1 <- -qnorm((1-0.90)/2)  # 90% multiplier
interval2 <- -qnorm((1-0.95)/2)  # 95% multiplier
mylabels <- c("(1)\nNative\nprogressive\n(N=220)", "(2)\nNative\nneutral\n(N=192)", "(3)\nNative\nregressive\n(N=197)",
              "(4)\nHijab\nprogressive\n(N=198)", "(5)\nHijab\nneutral\n(N=215)", "(6)\nHijab\nregressive\n(N=204)")

pd <- position_dodge(0.1)
pdf("offset_iteration.pdf", width = 7, height = 6)
offsetplot <- ggplot(offtest, aes(x=factor(offset), y=100*anyhelp, fill=factor(offset))) +
  geom_bar(position=pd, stat="identity", width=0.45, alpha=0.9) +
  geom_errorbar(aes(ymin = 100*(anyhelp - se*interval2), ymax = 100*(anyhelp + se*interval2)),
                width = 0.1, position = position_dodge(width = 1/2)) +
  geom_text(aes(label = point), size = 4.0, vjust=-0.5, hjust = -0.4, nudge_x = 0.05) +
  ggtitle(" ") +
  xlab("") +
  ylab("Assistance Rates (%)") +
  ylim(0.0, 114) +
  scale_x_discrete(breaks=c("1", "2", "3", "4", "5", "6"), labels=mylabels)+
  theme_minimal() +
  theme(axis.text.y=element_text(colour = "gray30", size=11), axis.ticks.y=element_blank()) +
  theme(axis.text.x=element_text(colour = "gray30", size=11), axis.ticks.x=element_line(colour="gray30"))
offsetplot<- offsetplot + geom_segment(aes(x=1, y=90, xend=1.2, yend=93), colour="darkgray") +
  geom_segment(aes(x=1.2, y=93, xend=2.8, yend=93), colour="darkgray") +
  geom_segment(aes(x=2.8, y=93, xend=3.0, yend=90), colour="darkgray")
offsetplot <- offsetplot + annotate("text", x=2, y=96, label="-0.2%p (P=0.956)", size=3)
offsetplot<- offsetplot + geom_segment(aes(x=2, y=100, xend=2.2, yend=103), colour="darkgray") +
  geom_segment(aes(x=2.2, y=103, xend=3.8, yend=103), colour="darkgray") +
  geom_segment(aes(x=3.8, y=103, xend=4.0, yend=100), colour="darkgray")
offsetplot <- offsetplot + annotate("text", x=3, y=106, label="2.8%p (P=0.525)", size=3)
offsetplot<- offsetplot + geom_segment(aes(x=4, y=84, xend=4.2, yend=87), colour="darkgray") +
  geom_segment(aes(x=4.2, y=87, xend=5.8, yend=87), colour="darkgray") +
  geom_segment(aes(x=5.8, y=87, xend=6.0, yend=84), colour="darkgray")
offsetplot <- offsetplot + annotate("text", x=5, y=90, label="10.5%p (P=0.024)", size=3)
offsetplot<- offsetplot + geom_segment(aes(x=2, y=108, xend=2.2, yend=111), colour="darkgray") +
  geom_segment(aes(x=2.2, y=111, xend=4.8, yend=111), colour="darkgray") +
  geom_segment(aes(x=4.8, y=111, xend=5.0, yend=108), colour="darkgray")
offsetplot <- offsetplot + annotate("text", x=3.5, y=114, label="9.1%p (P=0.044)", size=3)
offsetplot <- offsetplot + scale_fill_manual(values=c("#000066","#0000CC", "#3366CC",
                                                      "#FF6666", "#FF0000", "#990000"))
offsetplot <- offsetplot + theme(legend.position="none")
print(offsetplot)
dev.off()

print(offsetplot)


pd <- position_dodge(0.1)
pdf("offset_iteration_bw.pdf", width = 7, height = 6)
offsetplot <- ggplot(offtest, aes(x=factor(offset), y=100*anyhelp, fill=factor(offset))) +
  geom_bar(position=pd, stat="identity", width=0.45, alpha=0.9) +
  geom_errorbar(aes(ymin = 100*(anyhelp - se*interval2), ymax = 100*(anyhelp + se*interval2)),
                width = 0.1, position = position_dodge(width = 1/2)) +
  geom_text(aes(label = point), size = 4.0, vjust=-0.5, hjust = -0.4, nudge_x = 0.05) +
  ggtitle(" ") +
  xlab("") +
  ylab("Assistance Rates (%)") +
  ylim(0.0, 114) +
  scale_x_discrete(breaks=c("1", "2", "3", "4", "5", "6"), labels=mylabels)+
  theme_minimal() +
  theme(axis.text.y=element_text(colour = "gray30", size=11), axis.ticks.y=element_blank()) +
  theme(axis.text.x=element_text(colour = "gray30", size=11), axis.ticks.x=element_line(colour="gray30"))
offsetplot<- offsetplot + geom_segment(aes(x=1, y=90, xend=1.2, yend=93), colour="darkgray") +
  geom_segment(aes(x=1.2, y=93, xend=2.8, yend=93), colour="darkgray") +
  geom_segment(aes(x=2.8, y=93, xend=3.0, yend=90), colour="darkgray")
offsetplot <- offsetplot + annotate("text", x=2, y=96, label="-0.2%p (P=0.956)", size=3)
offsetplot<- offsetplot + geom_segment(aes(x=2, y=100, xend=2.2, yend=103), colour="darkgray") +
  geom_segment(aes(x=2.2, y=103, xend=3.8, yend=103), colour="darkgray") +
  geom_segment(aes(x=3.8, y=103, xend=4.0, yend=100), colour="darkgray")
offsetplot <- offsetplot + annotate("text", x=3, y=106, label="2.8%p (P=0.525)", size=3)
offsetplot<- offsetplot + geom_segment(aes(x=4, y=84, xend=4.2, yend=87), colour="darkgray") +
  geom_segment(aes(x=4.2, y=87, xend=5.8, yend=87), colour="darkgray") +
  geom_segment(aes(x=5.8, y=87, xend=6.0, yend=84), colour="darkgray")
offsetplot <- offsetplot + annotate("text", x=5, y=90, label="10.5%p (P=0.024)", size=3)
offsetplot<- offsetplot + geom_segment(aes(x=2, y=108, xend=2.2, yend=111), colour="darkgray") +
  geom_segment(aes(x=2.2, y=111, xend=4.8, yend=111), colour="darkgray") +
  geom_segment(aes(x=4.8, y=111, xend=5.0, yend=108), colour="darkgray")
offsetplot <- offsetplot + annotate("text", x=3.5, y=114, label="9.1%p (P=0.044)", size=3)
offsetplot <- offsetplot + scale_fill_grey()
offsetplot <- offsetplot + theme(legend.position="none")
print(offsetplot)
dev.off()

print(offsetplot)


##### Table 2: Effects of ideas on bias by gender #####

indh2   <- felm(indhelp~h2  | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=phonelong)
indh2f  <- felm(indhelp~h2  | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2m  <- felm(indhelp~h2  | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh2a  <- felm(indhelp~h2a | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=phonelong)
indh2af <- felm(indhelp~h2a | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2am <- felm(indhelp~h2a | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh2b  <- felm(indhelp~h2b | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=phonelong)
indh2bf <- felm(indhelp~h2b | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2bm <- felm(indhelp~h2b | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh2c  <- felm(indhelp~h2c | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=phonelong)
indh2cf <- felm(indhelp~h2c | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2cm <- felm(indhelp~h2c | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))

stargazer(indh2af, indh2am, indh2bf, indh2bm, indh2cf, indh2cm,
          dep.var.caption = "Hijab vs native",
          dep.var.labels = c("Did an individual bystander help?"),
          type="text", 
          keep=c("h2", "h2a", "h2b", "h2c", "Constant"),
          add.lines = list(c("Gender Attitude Condition", "Progressive","Progressive","Regressive","Regressive", "Neutral", "Neutral"),
                           c("Bystander Gender", "Female", "Male", "Female", "Male", "Female", "Male"),
                           c("Fixed Effects", "Yes", "Yes", "Yes", "Yes", "Yes", "Yes")),
          keep.stat=c("n"),
          no.space=TRUE)


 
##### Figure 6 #####
##### Not created through R code (screen capture)


##### IAT Results in text #####
# analysis using R package IATGEN
# devtools::install_github("iatgen/iatgen")
library(iatgen)
library(stringr)

# importing IAT data from hijab survey
dat <- read.csv(file="iatdata.csv", header=T)

# ### Collapse  IAT critical blocks  down ####
dat$compatible.crit <- combineIATfourblocks(dat$Q4.RP4, dat$Q18.LP4, dat$Q14.RN7, dat$Q28.LN7)
dat$incompatible.crit <- combineIATfourblocks(dat$Q7.RP7, dat$Q21.LP7, dat$Q11.RN4, dat$Q25.LN4)

# ### Collapse  IAT practice blocks ####
dat$compatible.prac <- combineIATfourblocks(dat$Q3.RP3, dat$Q17.LP3, dat$Q13.RN6, dat$Q27.LN6)
dat$incompatible.prac <- combineIATfourblocks(dat$Q6.RP6, dat$Q20.LP6, dat$Q10.RN3, dat$Q24.LN3)

# ### Clean the IAT ###
# ## D-BUILT.IN: USE THIS IF FORCED ERROR CORRECTION WAS ENABLED PER GREENWALD ET AL 2003
clean <- cleanIAT(dat$compatible.prac, dat$compatible.crit, dat$incompatible.prac, dat$incompatible.crit, error.penalty = FALSE)

# ### NUMBER OF PARTICIPANTS WHO COMPLETED THE IAT ###
sum(!clean$skipped)

# ### TIMEOUT DROP RATE (% of TRIALS) ###
clean$timeout.rate

# ### LOWER TAIL DROP RATE (% of TRIALS) ###
# # NOTE: DEFAULT DATA CLEANING PROCEDURE DOES NOT DROP FAST TRIALS (ONLY FAST PARTICIPANTS) SO THIS WILL BE ZERO
# # UNLESS THAT FEATURES IS TURNED ON
clean$fasttrial.rate

# ### FAST PARTICIPANT 'BUTTON MASHER' DROP COUNT AND RATE (% of SAMPLE) ###
clean$fastprt.count
clean$fastprt.rate

# ### ERROR RATE ###
clean$error.rate


# ### SCORING: POSITIVE SCORE FAVORS WHICHEVER BLOCKS WERE ENTERED FIRST INTO CLEANER - AKA COMPATIBLE ###
dscore <- clean$D
mean(clean$D, na.rm=T) # Mean D score 0.72
sd(clean$D, na.rm=T)   # SD = 0.44
t.test(clean$D)

# Merging d scores with original data set
dat$dscores <- dscore

# D Scores by Gender
# Men
mean(dat$dscore[dat$gender=="männlich"], na.rm=T)
sd(dat$dscore[dat$gender=="männlich"], na.rm=T)

# Women
mean(dat$dscore[dat$gender=="weiblich"], na.rm=T)
sd(dat$dscore[dat$gender=="weiblich"], na.rm=T)


##### Figure 7: Evaluations of video of experiment #####

data <- read.csv("hijabsurvey.csv", header=T, sep=",",stringsAsFactors = F)

# removing header rows from qualtrics output
obs <- data[c(3:nrow(data)),]

# subsetting to complete responses and responses that took longer than 600 seconds
obs$Duration..in.seconds. <- as.numeric(as.character(obs$Duration..in.seconds.))
obs$incomplete <- ifelse(is.na(as.factor(obs$Q35)),1,0)
obs2 <- subset(obs, obs$incomplete==0)
summary(obs2$Duration..in.seconds.)

valid <- subset(obs2,obs2$Duration..in.seconds.>=600)
summary(valid$Duration..in.seconds.)

# gender:
valid$gender <- as.factor(valid$gender)
valid$female <- ifelse(valid$gender=="weiblich", 1, 0)
valid$female <- ifelse(valid$gender=="divers", NA, valid$female)

# immigration background:
valid$mother <- as.factor(valid$mother)
valid$father <- as.factor(valid$father)

valid$immigrant <- ifelse(valid$mother !="in Deutschland" | valid$father !="in Deutschland", 1, 0)

valid <- subset(valid, valid$immigrant==0)

### Plotting Video evaluations:
summary(as.numeric(as.character(valid$Q76_Page.Submit))) #time for first video
mean(ifelse(as.numeric(as.character(valid$Q76_Page.Submit)) < 40, 1, 0),na.rm=T)

summary(as.numeric(as.character(valid$Q70_Page.Submit))) #time for second video
mean(ifelse(as.numeric(as.character(valid$Q70_Page.Submit)) < 18, 1, 0),na.rm=T)

valid$valid_video <- ifelse((!is.na(valid$Q76_Page.Submit) & valid$Q76_Page.Submit > 40) | (!is.na(valid$Q70_Page.Submit) & valid$Q70_Page.Submit > 18), 1, 0)

video <- subset(valid, valid$valid_video==1)

video$Q68_1 <- as.factor(video$Q68_1)
video$Q68_2 <- as.factor(video$Q68_2)
video$Q68_3 <- as.factor(video$Q68_3)
video$Q68_4 <- as.factor(video$Q68_4)
video$Q68_5 <- as.factor(video$Q68_5)

video$Q68_1[video$Q68_1=="" & video$Q68_2=="" & video$Q68_3=="" & video$Q68_4=="" & video$Q68_5==""] <- NA
video$Q68_2[video$Q68_1=="" & video$Q68_2=="" & video$Q68_3=="" & video$Q68_4=="" & video$Q68_5==""] <- NA
video$Q68_3[video$Q68_1=="" & video$Q68_2=="" & video$Q68_3=="" & video$Q68_4=="" & video$Q68_5==""] <- NA
video$Q68_4[video$Q68_1=="" & video$Q68_2=="" & video$Q68_3=="" & video$Q68_4=="" & video$Q68_5==""] <- NA
video$Q68_5[video$Q68_1=="" & video$Q68_2=="" & video$Q68_3=="" & video$Q68_4=="" & video$Q68_5==""] <- NA

video$video_matingcompetition <- ifelse(video$Q68_1=="...weil sie eifersüchtig auf junge muslimische Frauen sind.", 1, 0)
video$video_labormarketcompetition <- ifelse(video$Q68_2=="...weil sie verärgert sind, dass muslimische Migrantinnen Arbeitsplätze von Deutschen wegnehmen.", 1, 0)
video$video_welfarequeen <- ifelse(video$Q68_3=="...weil sie denken, dass muslimische Migrantinnen zu viel finanzielle Unterstützung von Staat erhalten.", 1, 0)
video$video_genderequality <- ifelse(video$Q68_4=="...weil sie denken, dass Frauen mit Kopftuch Ansichten zu Gleichstellungsfragen haben, die nicht mehr zeitgemäß sind.", 1, 0)
video$video_securityrisk <- ifelse(video$Q68_5=="...weil sie Angst haben, dass Migrantinnen mit Kopftuch ihnen gefährlich werden könnten.", 1, 0)


mean(video$video_matingcompetition, na.rm=T)
mean(video$video_labormarketcompetition, na.rm=T)
mean(video$video_welfarequeen, na.rm=T)
mean(video$video_genderequality, na.rm=T)
mean(video$video_securityrisk, na.rm=T)

video_evaluations <- data.frame(
  Explanations = c("Mating Competition","Job Competition", "Welfare Dependence", "Gender Equality", "Security Risk"),
  Percent = c(
    (mean(video$video_matingcompetition, na.rm=T)*100),
    (mean(video$video_labormarketcompetition, na.rm=T)*100),
    (mean(video$video_welfarequeen, na.rm=T)*100),
    (mean(video$video_genderequality, na.rm=T)*100),
    (mean(video$video_securityrisk, na.rm=T)*100))
)

video_evaluations

# barplot
p <- ggplot(data=video_evaluations, aes(x=Explanations, y=Percent, fill=Explanations)) +
     scale_fill_manual(values=c("#d7191c", "#fdae61", "#ffffbf", "#abd9e9", "#2c7bb6")) + 
     coord_flip() +
     ylim(0, 70) +
     geom_bar(stat="identity") +
     theme_minimal() + 
     scale_x_discrete(limits=c("Gender Equality", "Security Risk", "Welfare Dependence", "Mating Competition", "Job Competition"))
print(p)

p <- ggplot(data=video_evaluations, aes(x=Explanations, y=Percent, fill=Explanations)) +
  scale_fill_grey() + 
  coord_flip() +
  ylim(0, 70) +
  geom_bar(stat="identity") +
  theme_minimal() + 
  scale_x_discrete(limits=c("Gender Equality", "Security Risk", "Welfare Dependence", "Mating Competition", "Job Competition"))
print(p)

ggsave("video_evaluations_bw.pdf", width=6, height=3)


##### Figure 8: Word cloud of open-ended responses #####

library(wordcloud)
library(RColorBrewer)
library(wordcloud2)
library(tm)
library(dplyr)

valid$q53alltext <- paste(valid$Q53_1, valid$Q53_2, valid$Q53_3, valid$Q53_4, valid$Q53_5, 
                          sep = " ", collapse = NULL)

# Women
q53women <- valid %>%
  dplyr::filter(gender=="weiblich") %>%
  dplyr::select(q53alltext)

q53women <- paste(unlist(t(q53women)), collapse=" ")

q53women <- Corpus(VectorSource(q53women))

# The warnings from executing these functions does not affect the analysis
# and is a natural feature of text cleaning.  
# The warnings have therefore been suppressed.

suppressWarnings(q53women <- q53women %>%
  tm_map(removeNumbers) %>%
  tm_map(removePunctuation) %>%
  tm_map(stripWhitespace))
  
suppressWarnings(q53women <- tm_map(q53women, content_transformer(tolower)))
suppressWarnings(q53women <- tm_map(q53women, removeWords, stopwords("german")))

dtm <- TermDocumentMatrix(q53women) 
matrix <- as.matrix(dtm) 
words <- sort(rowSums(matrix),decreasing=TRUE) 
dfw <- data.frame(word = names(words),freq=words)
names(dfw)
dfw <- dfw %>%
  filter(dfw$word!="unterdrückung" & dfw$word!="unterdrückt")
unter <- c("unterdrückt", 121)
dfw <- rbind(dfw, unter)
dfw$freq <- as.numeric(dfw$freq)

# Please run the set.seed line and the wordcloud function together.
set.seed(02212020) # for reproducibility 
pdf("wc_women_bw.pdf", width = 6, height = 4)
suppressWarnings(wordcloud(words = dfw$word, freq = dfw$freq, min.freq = 8,           
          max.words=200, random.order=FALSE, rot.per=0.35,            
          colors="black"))
dev.off()


# Men
q53men <- valid %>%
  dplyr::filter(gender=="männlich") %>%
  dplyr::select(q53alltext)

q53men <- paste(unlist(t(q53men)), collapse=" ")

q53men <- Corpus(VectorSource(q53men))

# The warnings from executing these functions does not affect the analysis
# and is a natural feature of text cleaning.  
# The warnings have therefore been suppressed.

suppressWarnings(q53men <- q53men %>%
  tm_map(removeNumbers) %>%
  tm_map(removePunctuation) %>%
  tm_map(stripWhitespace))

suppressWarnings(q53men <- tm_map(q53men, content_transformer(tolower)))
suppressWarnings(q53men <- tm_map(q53men, removeWords, stopwords("german")))

dtm <- TermDocumentMatrix(q53men) 
matrix <- as.matrix(dtm) 
words <- sort(rowSums(matrix),decreasing=TRUE) 
df <- data.frame(word = names(words),freq=words)
names(df)

df <- df %>%
  filter(df$word!="unterdrückung" & df$word!="unterdrückt")


unter <- c("unterdrückt", 70)
df <- rbind(df, unter)
df$freq <- as.numeric(df$freq)

# Please run the set.seed line and the wordcloud function together.
set.seed(02212020) # for reproducibility 
pdf("wc_men_bw.pdf", width = 6, height = 4)
suppressWarnings(wordcloud(words = df$word, freq = df$freq, min.freq = 8,           
          max.words=200, random.order=FALSE, rot.per=0.35,            
          colors="black"))
dev.off()


#####################################
#### Appendix Figures and Tables ####
#####################################
detach(package:tm, unload=TRUE)
detach(package:NLP, unload=TRUE)


##### Figure 1 ~ 2 ##### 

# Not created through R Code


##### Figure 3 #####

# Please run FigureA3.R to generate Figure A3 in the SI Appendix.
# We keep this analysis code seperate because we are not permitted to upload
# the ALLBUS data set required to generate the Figure. See FigureA3.R for
# specific details as to how to reproduce Figure A3.



##### Table A1 #####

# Balance Tables for Plots #

covariates <- c("women", "hpcount", "immcount", "youngcount")
teststat <- c("mean.Tr", "mean.Co", "T pval")

# (1) vs (2): Native versus Immigrant control
phonecall$nvic[phonecall$trtype==7 | phonecall$trtype==8 | phonecall$trtype==9] <- 1
phonecall$nvic[phonecall$trtype==4 | phonecall$trtype==5 | phonecall$trtype==6] <- 0

tests <- list()
tests[[1]] <- t.test(bystander ~ nvic, data = phonecall, paired = F)
tests[[2]] <- t.test(women ~ nvic, data = phonecall, paired = F)
tests[[3]] <- t.test(hpcount ~ nvic, data = phonecall, paired = F)
tests[[4]] <- t.test(immcount ~ nvic, data = phonecall, paired = F)
tests[[5]] <- t.test(youngcount ~ nvic, data = phonecall, paired = F)
# repeat for all tests
# there are probably faster ways than doing all of that by hand

# extract your values using `sapply`
testnvic <- sapply(tests, function(x) {
  c(x$estimate[1],
    x$estimate[2],
    ci.lower = x$conf.int[1],
    ci.upper = x$conf.int[2],
    p.value = x$p.value)
})

testnvic <- as.data.frame(testnvic)
kable(testnvic, "latex", booktabs=TRUE) %>%
  kable_styling(position="center")

# (2) vs (3): Immigrant control versus Immigrant Hijab
phonecall$icvih[phonecall$trtype==4 | phonecall$trtype==5 | phonecall$trtype==6] <- 1
phonecall$icvih[phonecall$trtype==1 | phonecall$trtype==2 | phonecall$trtype==3] <- 0

tests <- list()
tests[[1]] <- t.test(bystander ~ icvih, data = phonecall, paired = F)
tests[[2]] <- t.test(women ~ icvih, data = phonecall, paired = F)
tests[[3]] <- t.test(hpcount ~ icvih, data = phonecall, paired = F)
tests[[4]] <- t.test(immcount ~ icvih, data = phonecall, paired = F)
tests[[5]] <- t.test(youngcount ~ icvih, data = phonecall, paired = F)
# repeat for all tests
# there are probably faster ways than doing all of that by hand

# extract your values using `sapply`
testicvih <- sapply(tests, function(x) {
  c(x$estimate[1],
    x$estimate[2],
    ci.lower = x$conf.int[1],
    ci.upper = x$conf.int[2],
    p.value = x$p.value)
})

testicvih <- as.data.frame(testicvih)
kable(testicvih, "latex", booktabs=TRUE) %>%
  kable_styling(position="center")


# (1) vs (3): Native versus Immigrant Hijab
phonecall$nvih[phonecall$trtype==7 | phonecall$trtype==8 | phonecall$trtype==9] <- 1
phonecall$nvih[phonecall$trtype==1 | phonecall$trtype==2 | phonecall$trtype==3] <- 0

tests <- list()
tests[[1]] <- t.test(bystander ~ nvih, data = phonecall, paired = F)
tests[[2]] <- t.test(women ~ nvih, data = phonecall, paired = F)
tests[[3]] <- t.test(hpcount ~ nvih, data = phonecall, paired = F)
tests[[4]] <- t.test(immcount ~ nvih, data = phonecall, paired = F)
tests[[5]] <- t.test(youngcount ~ nvih, data = phonecall, paired = F)
# repeat for all tests
# there are probably faster ways than doing all of that by hand

# extract your values using `sapply`
testnvih <- sapply(tests, function(x) {
  c(x$estimate[1],
    x$estimate[2],
    ci.lower = x$conf.int[1],
    ci.upper = x$conf.int[2],
    p.value = x$p.value)
})

testnvih <- as.data.frame(testnvih)
kable(testnvih, "latex", booktabs=TRUE) %>%
  kable_styling(position="center")


##### Table A2 #####

# (1) vs (3): Native progressive versus Native regressive

tests <- list()
tests[[1]] <- t.test(bystander ~ h6c, data = phonecall, paired = F)
tests[[2]] <- t.test(women ~ h6c, data = phonecall, paired = F)
tests[[3]] <- t.test(hpcount ~ h6c, data = phonecall, paired = F)
tests[[4]] <- t.test(immcount ~ h6c, data = phonecall, paired = F)
tests[[5]] <- t.test(youngcount ~ h6c, data = phonecall, paired = F)
# repeat for all tests
# there are probably faster ways than doing all of that by hand

# extract your values using `sapply`
testh6c <- sapply(tests, function(x) {
  c(x$estimate[1],
    x$estimate[2],
    ci.lower = x$conf.int[1],
    ci.upper = x$conf.int[2],
    p.value = x$p.value)
})

testh6c <- as.data.frame(testh6c)
kable(testh6c, "latex", booktabs=TRUE) %>%
  kable_styling(position="center")


# (2) vs (4): Native neutral versus hijab progressive

tests <- list()
tests[[1]] <- t.test(bystander ~ h8a, data = phonecall, paired = F)
tests[[2]] <- t.test(women ~ h8a, data = phonecall, paired = F)
tests[[3]] <- t.test(hpcount ~ h8a, data = phonecall, paired = F)
tests[[4]] <- t.test(immcount ~ h8a, data = phonecall, paired = F)
tests[[5]] <- t.test(youngcount ~ h8a, data = phonecall, paired = F)
# repeat for all tests
# there are probably faster ways than doing all of that by hand

# extract your values using `sapply`
testh8a <- sapply(tests, function(x) {
  c(x$estimate[1],
    x$estimate[2],
    ci.lower = x$conf.int[1],
    ci.upper = x$conf.int[2],
    p.value = x$p.value)
})

testh8a <- as.data.frame(testh8a)
kable(testh8a, "latex", booktabs=TRUE) %>%
  kable_styling(position="center")

# (2) vs (5): Native neutral versus hijab neutral

phonecall$nnvhn[phonecall$trtype==9] <- 0
phonecall$nnvhn[phonecall$trtype==1] <- 1

tests <- list()
tests[[1]] <- t.test(bystander ~ nnvhn, data = phonecall, paired = F)
tests[[2]] <- t.test(women ~ nnvhn, data = phonecall, paired = F)
tests[[3]] <- t.test(hpcount ~ nnvhn, data = phonecall, paired = F)
tests[[4]] <- t.test(immcount ~ nnvhn, data = phonecall, paired = F)
tests[[5]] <- t.test(youngcount ~ nnvhn, data = phonecall, paired = F)
# repeat for all tests
# there are probably faster ways than doing all of that by hand

# extract your values using `sapply`
testnnvhn <- sapply(tests, function(x) {
  c(x$estimate[1],
    x$estimate[2],
    ci.lower = x$conf.int[1],
    ci.upper = x$conf.int[2],
    p.value = x$p.value)
})

testnnvhn <- as.data.frame(testnnvhn)
kable(testnnvhn, "latex", booktabs=TRUE) %>%
  kable_styling(position="center")

# (4) vs (6): Hijab progressive versus Hijab regressive
tests <- list()
tests[[1]] <- t.test(bystander ~ h6a, data = phonecall, paired = F)
tests[[2]] <- t.test(women ~ h6a, data = phonecall, paired = F)
tests[[3]] <- t.test(hpcount ~ h6a, data = phonecall, paired = F)
tests[[4]] <- t.test(immcount ~ h6a, data = phonecall, paired = F)
tests[[5]] <- t.test(youngcount ~ h6a, data = phonecall, paired = F)
# repeat for all tests
# there are probably faster ways than doing all of that by hand

# extract your values using `sapply`
testh6a <- sapply(tests, function(x) {
  c(x$estimate[1],
    x$estimate[2],
    ci.lower = x$conf.int[1],
    ci.upper = x$conf.int[2],
    p.value = x$p.value)
})

testh6a <- as.data.frame(testh6a)
kable(testh6a, "latex", booktabs=TRUE) %>%
  kable_styling(position="center")


##### Table A3: Manipulation Checks #####

debriefing1 <- as.data.frame(read_survey("debriefing_pilot.csv"))
debriefing2 <- as.data.frame(read_survey("debriefing_followup.csv"))


# cleaning/recoding data:
debriefing1$uniqueID <- as.integer(debriefing1$ID)
debriefing1 <- debriefing1 %>%
  group_by(uniqueID) %>%
  top_n(n=-1,wt=StartDate)

debriefing1$noticed <- ifelse(debriefing1$notice=="Ja",1,NA)
debriefing1$noticed <- ifelse(debriefing1$notice=="Nein",0,debriefing1$noticed)
debriefing1$noticed_call <- ifelse(debriefing1$behavior=="…erhielt sie einen Anruf auf ihrem Handy.",1,0)
debriefing1$sister_correct_treatment <- ifelse(debriefing1$sisterdo  %in%  "richtig [nicht vorlesen]"|debriefing1$sisterdo2  %in% "richtig [nicht vorlesen]",1,0)


debriefing2$noticed <- ifelse(debriefing2$notice=="Ja",1,NA)
debriefing2$noticed <- ifelse(debriefing2$notice=="Nein",0,debriefing2$noticed)
debriefing2$noticed_call <- ifelse(debriefing2$behavior=="…erhielt sie einen Anruf auf ihrem Handy.",1,0)
debriefing2$sister_correct_treatment <- ifelse(debriefing2$sisterdo  %in%  "richtig [nicht vorlesen]"|debriefing2$sisterdo2  %in% "richtig [nicht vorlesen]",1,0)

# merge data:
debriefing <- rbind(debriefing1[c("noticed","noticed_call","sister_correct_treatment")],debriefing2[c("noticed","noticed_call","sister_correct_treatment")])

summary(debriefing$noticed)
summary(debriefing$noticed_call)
summary(debriefing$sister_correct_treatment)


debriefing <- rbind(
  c("Noticed the woman", mean(debriefing$noticed, na.rm=T), length(!is.na(debriefing$noticed))),
  c("Noticed the call", mean(debriefing$noticed_call, na.rm=T), length(!is.na(debriefing$noticed_call))),
  c("Recalled treatment direction", mean(debriefing$sister_correct_treatment, na.rm=T), length(!is.na(debriefing$sister_correct_treatment)))
)



colnames(debriefing) <- c("Outcome","Rate","n")
debriefing <- as.data.frame(debriefing)
debriefing[,2] <- round(as.numeric(as.character(debriefing[,2])),3)

stargazer(debriefing, type="text", summary=F,rownames=F)


##### Table A4: Hijab versus native comparison: iteration level analysis #####
hvn <- felm(anyhelp~h2 | 0 | 0 | 0, data=phonecall)
hvn1 <- felm(anyhelp~h2a | 0 | 0 | 0, data=phonecall)
hvn2 <- felm(anyhelp~h2b | 0 | 0 | 0, data=phonecall)
hvn3 <- felm(anyhelp~h2c | 0 | 0 | 0, data=phonecall)


stargazer(hvn, hvn1, hvn2, hvn3, 
          dep.var.caption = "Hijab versus native",
          dep.var.labels = c("Any help?"),
          type="text", 
          omit.stat = c("f"),
          add.lines = list(c("Message Type", "Pooled", "Progressive", "Neutral", "Regressive")),
          keep.stat=c("n"))


##### Table A5: Progressive vs regressive gender attitude comparison: iteration level analysis #####
pvr <-  felm(anyhelp~h6  | 0 | 0 | 0, data=phonecall)
pvr1 <- felm(anyhelp~h6a | 0 | 0 | 0, data=phonecall)
pvr2 <- felm(anyhelp~h6b | 0 | 0 | 0, data=phonecall)
pvr3 <- felm(anyhelp~h6c | 0 | 0 | 0, data=phonecall)


stargazer(pvr, pvr1, pvr2, pvr3,
          dep.var.caption = "Hijab versus native",
          dep.var.labels = c("Any help?"),
          type="text", 
          omit.stat = c("f"),
          add.lines = list(c("Identity Type", "Pooled", "Hijab", "No Hijab", "Native")),
          keep.stat=c("n"))


##### Figure A4: Discrimination against immigrants, bystanders who are perceived as natives #####
phonecall$anyhelp2 <- ifelse((phonecall$thelp_1=="Helped" & phonecall$charac.3_1=="N") | 
                               (phonecall$thelp_2=="Helped" & phonecall$charac.3_2=="N") |
                               (phonecall$thelp_3=="Helped" & phonecall$charac.3_3=="N") |
                               (phonecall$thelp_4=="Helped" & phonecall$charac.3_4=="N") | 
                               (phonecall$thelp_5=="Helped" & phonecall$charac.3_5=="N"), 1, 0)


# Native versus Immigrant Hijab
summary(lm(anyhelp2 ~ h2, data=phonecall))
# Native versus Immigrant Control
summary(lm(anyhelp2 ~ nvic , data=phonecall))
# Immigrant Control vs Immigrant Hijab
summary(lm(anyhelp2 ~ icvih, data=phonecall))

disttest2 <- Rmisc::summarySE(phonecall, measurevar="anyhelp2", groupvars=c("omnidist"))
disttest2 <- disttest2[which(disttest2$omnidist==1|disttest2$omnidist==2|disttest2$omnidist==3), ]

disttest2$point <- sprintf(disttest2$anyhelp*100, fmt = '%#.2f')

interval1 <- -qnorm((1-0.90)/2)  # 90% multiplier
interval2 <- -qnorm((1-0.95)/2)  # 95% multiplier
mylabels <- c("(1)\nNative", "(2)\nImmigrant\n control", "(3)\nImmigrant\nw/hijab")

pd <- position_dodge(0.1)
pdf("distplot_iteration_noimm.pdf", width = 6, height = 5)
distplot2 <- ggplot(disttest2, aes(x=factor(omnidist), y=100*anyhelp2, fill=factor(omnidist))) +
  geom_bar(position=pd, stat="identity", width=0.45, alpha=0.9) +
  geom_errorbar(aes(ymin = 100*(anyhelp2 - se*interval2), ymax = 100*(anyhelp2 + se*interval2)),
                width = 0.1, position = position_dodge(width = 1/2)) +
  geom_text(aes(label = point), size = 4.0, vjust=-0.5, hjust = -0.4, nudge_x = 0.05) +
  ggtitle(" ") +
  xlab("") +
  ylab("Assistance Rates (%)") +
  ylim(0.0, 110) +
  scale_x_discrete(breaks=c("1", "2", "3"), labels=mylabels)+
  theme_minimal() +
  theme(axis.text.y=element_text(colour = "gray30", size=11), axis.ticks.y=element_blank()) +
  theme(axis.text.x=element_text(colour = "gray30", size=11), axis.ticks.x=element_line(colour="gray30"))
distplot2<- distplot2 + geom_segment(aes(x=1, y=93, xend=1.2, yend=96), colour="darkgray") +
  geom_segment(aes(x=1.2, y=96, xend=1.8, yend=96), colour="darkgray") +
  geom_segment(aes(x=1.8, y=96, xend=2, yend=93), colour="darkgray")
distplot2 <- distplot2 + annotate("text", x=1.5, y=100, label="1.9%p (p=0.456)", size=3)
distplot2 <- distplot2 + geom_segment(aes(x=2, y=89, xend=2.2, yend=92), colour="darkgray") +
  geom_segment(aes(x=2.2, y=92, xend=2.8, yend=92), colour="darkgray") +
  geom_segment(aes(x=2.8, y=92, xend=3, yend=89), colour="darkgray")
distplot2 <- distplot2 + annotate("text", x=2.5, y=96, label="5.8%p (p=0.03)", size=3)
distplot2 <- distplot2+ geom_segment(aes(x=1, y=102, xend=1.2, yend=105), colour="darkgray") +
  geom_segment(aes(x=1.2, y=105, xend=2.8, yend=105), colour="darkgray") +
  geom_segment(aes(x=2.8, y=105, xend=3, yend=102), colour="darkgray")
distplot2 <- distplot2 + annotate("text", x=2, y=109, label="7.7%p (P=0.003)", size=3)
distplot2 <- distplot2 + scale_fill_manual(values=c("#0072B2","#FF6666", "#FF0000"))
distplot2 <- distplot2 + theme(legend.position="none")
print(distplot2)
dev.off()

print(distplot2)

# Figure A5: Offsetting effects of progressive gender attitudes on discrimination, 
# bystanders who are perceived as natives


# native progressive vs regressive
summary(lm(anyhelp2 ~ h6c, data=phonecall))
# hijab progressive vs regressive
summary(lm(anyhelp2 ~ h6a, data=phonecall))
# native neutral vs hijab progressive
summary(lm(anyhelp2 ~ h9a, data=phonecall))
# native neutral vs hijab neutral
summary(lm(anyhelp2 ~ h2c, data=phonecall))

offtest2 <- Rmisc::summarySE(phonecall, measurevar="anyhelp2", groupvars=c("offset"))
offtest2 <- offtest2[which(offtest2$offset>=1 & offtest2$offset<=6), ]

offtest2$point <- sprintf(offtest2$anyhelp2*100, fmt = '%#.2f')
interval1 <- -qnorm((1-0.90)/2)  # 90% multiplier
interval2 <- -qnorm((1-0.95)/2)  # 95% multiplier
mylabels <- c("(1)\nNative\nprogressive", "(2)\nNative\nneutral", "(3)\nNative\nregressive",
              "(4)\nHijab\nprogressive", "(5)\nHijab\nneutral", "(6)\nHijab\nregressive")

pd <- position_dodge(0.1)
pdf("offset_iteration_noimm.pdf", width = 7, height = 6.5)
offsetplot2 <- ggplot(offtest2, aes(x=factor(offset), y=100*anyhelp2, fill=factor(offset))) +
  geom_bar(position=pd, stat="identity", width=0.45, alpha=0.9) +
  geom_errorbar(aes(ymin = 100*(anyhelp2 - se*interval2), ymax = 100*(anyhelp2 + se*interval2)),
                width = 0.1, position = position_dodge(width = 1/2)) +
  geom_text(aes(label = point), size = 4.0, vjust=-0.5, hjust = -0.4, nudge_x = 0.05) +
  ggtitle(" ") +
  xlab("") +
  ylab("Assistance Rates (%)") +
  ylim(0.0, 114) +
  scale_x_discrete(breaks=c("1", "2", "3", "4", "5", "6"), labels=mylabels)+
  theme_minimal() +
  theme(axis.text.y=element_text(colour = "gray30", size=11), axis.ticks.y=element_blank()) +
  theme(axis.text.x=element_text(colour = "gray30", size=11), axis.ticks.x=element_line(colour="gray30"))
offsetplot2<- offsetplot2 + geom_segment(aes(x=1, y=90, xend=1.2, yend=93), colour="darkgray") +
  geom_segment(aes(x=1.2, y=93, xend=2.8, yend=93), colour="darkgray") +
  geom_segment(aes(x=2.8, y=93, xend=3.0, yend=90), colour="darkgray")
offsetplot2 <- offsetplot2 + annotate("text", x=2, y=96, label="-1.3%p (P=0.750)", size=3)
offsetplot2<- offsetplot2 + geom_segment(aes(x=2, y=100, xend=2.2, yend=103), colour="darkgray") +
  geom_segment(aes(x=2.2, y=103, xend=3.8, yend=103), colour="darkgray") +
  geom_segment(aes(x=3.8, y=103, xend=4.0, yend=100), colour="darkgray")
offsetplot2 <- offsetplot2 + annotate("text", x=3, y=106, label="1.2%p (P=0.803)", size=3)
offsetplot2<- offsetplot2 + geom_segment(aes(x=4, y=84, xend=4.2, yend=87), colour="darkgray") +
  geom_segment(aes(x=4.2, y=87, xend=5.8, yend=87), colour="darkgray") +
  geom_segment(aes(x=5.8, y=87, xend=6.0, yend=84), colour="darkgray")
offsetplot2 <- offsetplot2 + annotate("text", x=5, y=90, label="8.9%p (P=0.059)", size=3)
offsetplot2<- offsetplot2 + geom_segment(aes(x=2, y=108, xend=2.2, yend=111), colour="darkgray") +
  geom_segment(aes(x=2.2, y=111, xend=4.8, yend=111), colour="darkgray") +
  geom_segment(aes(x=4.8, y=111, xend=5.0, yend=108), colour="darkgray")
offsetplot2 <- offsetplot2 + annotate("text", x=3.5, y=114, label="7.63%p (P=0.100)", size=3)
offsetplot2 <- offsetplot2 + scale_fill_manual(values=c("#000066","#0000CC", "#3366CC",
                                                        "#FF6666", "#FF0000", "#990000"))
offsetplot2 <- offsetplot2 + theme(legend.position="none")
print(offsetplot2)
dev.off()

print(offsetplot2)


# Figure A6: Hijab vs native differences by message type and bystander gender: individual level analysis
library(broom)
indh2   <- tidy(indh2  )
indh2f  <- tidy(indh2f )
indh2m  <- tidy(indh2m )
indh2a  <- tidy(indh2a)
indh2af <- tidy(indh2af)
indh2am <- tidy(indh2am)
indh2b  <- tidy(indh2b)
indh2bf <- tidy(indh2bf)
indh2bm <- tidy(indh2bm)
indh2c  <- tidy(indh2c)
indh2cf <- tidy(indh2cf)
indh2cm <- tidy(indh2cm)

beta <- indh2$estimate
beta <- c(beta, indh2f$estimate) 
beta <- c(beta, indh2m$estimate) 
beta <- c(beta, indh2a$estimate) 
beta <- c(beta, indh2af$estimate)
beta <- c(beta, indh2am$estimate)
beta <- c(beta, indh2b$estimate) 
beta <- c(beta, indh2bf$estimate)
beta <- c(beta, indh2bm$estimate)
beta <- c(beta, indh2c$estimate) 
beta <- c(beta, indh2cf$estimate)
beta <- c(beta, indh2cm$estimate)

se <- indh2$std.error
se <- c(se, indh2f$std.error) 
se <- c(se, indh2m$std.error) 
se <- c(se, indh2a$std.error) 
se <- c(se, indh2af$std.error)
se <- c(se, indh2am$std.error)
se <- c(se, indh2b$std.error) 
se <- c(se, indh2bf$std.error)
se <- c(se, indh2bm$std.error)
se <- c(se, indh2c$std.error) 
se <- c(se, indh2cf$std.error)
se <- c(se, indh2cm$std.error)

coefplotd <- cbind(beta, se)
coefplotd <- as.data.frame(coefplotd)
coefplotd

coefplotd$rb <- sprintf("%0.3f", round(coefplotd$beta, digits = 4))

modelname <- c("Pooled", "Women", "Men", 
               "Pooled", "Women", "Men", 
               "Pooled", "Women", "Men",
               "Pooled", "Women", "Men")

coefplotd$modelname <- factor(modelname, level=c("Pooled", "Women", "Men"))

sample <- c("(1) All Messages", "(1) All Messages", "(1) All Messages",  
            "(2) Progressive Message", "(2) Progressive Message", "(2) Progressive Message",
            "(3) Regressive Message", "(3) Regressive Message", "(3) Regressive Message",
            "(4) Neutral Message", "(4) Neutral Message", "(4) Neutral Message")

coefplotd$sample <- factor(sample, level=c("(1) All Messages", "(2) Progressive Message", "(3) Regressive Message", "(4) Neutral Message"))

interval1 <- -qnorm((1-0.90)/2)  # 90% multiplier
interval2 <- -qnorm((1-0.95)/2)
interval3 <- -qnorm((1-0.99)/2)
class(coefplotd$se)

levels(coefplotd$modelname)

pd <- position_dodge(0.4)
library(forcats)
library(ggplot2)
indhijab <- ggplot(data=coefplotd, aes(x=fct_rev(sample), y=beta, color=factor(modelname), group=factor(modelname))) +
  geom_pointrange(aes(y = beta, ymin = beta - se*interval1,
                      ymax = beta + se*interval1),
                  lwd = 1, position = position_dodge(width = 1/2)) +
  geom_pointrange(aes(y = beta, ymin = beta - se*interval2,
                      ymax = beta + se*interval2),
                  lwd = 1/2, position = position_dodge(width = 1/2)) +
  # geom_pointrange(aes(y = beta, ymin = beta - se*interval3,
  #                     ymax = beta + se*interval3),
  #                 lwd = 1/4, position = position_dodge(width = 1/2)) +
  geom_point(position=pd, size=0.5) +
  #geom_text(position=pd, aes(label = rb), hjust=-2, vjust=-0.8, size = 3.5, color="#000000") +
  xlab("") +
  ylab("") +
  theme_linedraw() +
  ylim(-0.3, 0.1) +
  geom_hline(yintercept=0, linetype="dashed", color = "red") +
  theme(axis.text.y= element_text(size=12),
        axis.text.x= element_text(size=12)) +
  scale_color_manual(values=c("#000000", "#FF9900",  "#336633"),
                     name="Sample",
                     breaks=c("Men", "Women", "Pooled"),
                     labels=c("Men", "Women", "Pooled")) +
  #theme(legend.position = "none") +
  coord_flip()
print(indhijab)


# Table A6: Effects of Ideas on bias by gender, with number of female bystander fixed effects

indh2af <- felm(indhelp~h2a | bystandervalid + women + charac.2  + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2am <- felm(indhelp~h2a | bystandervalid + women + charac.2  + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh2b  <- felm(indhelp~h2b | bystandervalid + women + charac.2  + charac.4 | 0 | uniqueID, data=phonelong)
indh2bf <- felm(indhelp~h2b | bystandervalid + women + charac.2  + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2bm <- felm(indhelp~h2b | bystandervalid + women + charac.2  + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh2c  <- felm(indhelp~h2c | bystandervalid + women + charac.2  + charac.4 | 0 | uniqueID, data=phonelong)
indh2cf <- felm(indhelp~h2c | bystandervalid + women + charac.2  + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2cm <- felm(indhelp~h2c | bystandervalid + women + charac.2  + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))

stargazer(indh2af, indh2am, indh2bf, indh2bm, indh2cf, indh2cm,
          dep.var.caption = "Hijab vs native",
          dep.var.labels = c("Did an individual bystander help?"),
          type="text", 
          keep=c("h2", "h2a", "h2b", "h2c", "Constant"),
          add.lines = list(c("Bystander Gender", "Female", "Male", "Female", "Male", "Female", "Male"),
                           c("Message", "Progressive","Progressive","Regressive","Regressive", "Neutral", "Neutral")),
          keep.stat=c("n"),
          no.space=TRUE)


# Table A7: Progressive versus regressive attitude comparison by confederate type, 
# disaggregated by gender: individual level analysis

indh6   <- felm(indhelp~h6  | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=phonelong)
indh6f  <- felm(indhelp~h6  | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6m  <- felm(indhelp~h6  | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6af <- felm(indhelp~h6a | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6am <- felm(indhelp~h6a | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6bf <- felm(indhelp~h6b | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6bm <- felm(indhelp~h6b | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6cf <- felm(indhelp~h6c | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6cm <- felm(indhelp~h6c | bystandervalid + charac.2 +  charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))


stargazer(indh6af, indh6am, indh6bf, indh6bm, indh6cf, indh6cm,
          dep.var.caption = "Progressive versus regressive phone call",
          dep.var.labels = c("Did an individual bystander help?"),
          type="text", 
          keep=c("h6", "h6a", "h6b", "h6c", "Constant"),
          add.lines = list(c("Gender", "Female", "Male", "Female", "Male", "Female", "Male"),
                           c("Identity", "Hijab","Hijab","No Hijab","No Hijab", "Native", "Native")),
          keep.stat=c("n"),
          no.space=TRUE)


# Table A8: Progressive versus regressive attitude comparison by confederate type, 
# disaggregated by gender: individual level analysis, including number of female bystander fixed effects
indh6   <- felm(indhelp~h6  | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=phonelong)
indh6f  <- felm(indhelp~h6  | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6m  <- felm(indhelp~h6  | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6af <- felm(indhelp~h6a | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6am <- felm(indhelp~h6a | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6bf <- felm(indhelp~h6b | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6bm <- felm(indhelp~h6b | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6cf <- felm(indhelp~h6c | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6cm <- felm(indhelp~h6c | bystandervalid + women + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))


stargazer(indh6af, indh6am, indh6bf, indh6bm, indh6cf, indh6cm,
          dep.var.caption = "Progressive versus regressive phone call",
          dep.var.labels = c("Did an individual bystander help?"),
          type="text", 
          keep=c("h6", "h6a", "h6b", "h6c", "Constant"),
          add.lines = list(c("Gender", "Female", "Male", "Female", "Male", "Female", "Male"),
                           c("Identity", "Hijab","Hijab","No Hijab","No Hijab", "Native", "Native")),
          keep.stat=c("n"),
          no.space=TRUE)


# Table A9: Effects of ideas on bias by gender, perceived native German bystanders
phonelong$indhelp2[phonelong$thelp=="Helped"]       <- 1
phonelong$indhelp2[phonelong$thelp=="Did Not Help"] <- 0
phonelong$indhelp2[phonelong$thelp=="Walked away"] <- NA
phonelong$indhelp2[phonelong$thelp=="Wheelchair etc."] <- NA
summary(phonelong$indhelp2)
phonelong$indhelp2[phonelong$charac.3=="Y"] <- NA
summary(phonelong$indhelp2)

# Hijab versus native: number bystander fixed effects + number of female bystander fixed effect
indh2af <- felm(indhelp2 ~ h2a | bystandervalid  + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2am <- felm(indhelp2 ~ h2a | bystandervalid  + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh2b  <- felm(indhelp2 ~ h2b | bystandervalid  + charac.2 + charac.4 | 0 | uniqueID, data=phonelong)
indh2bf <- felm(indhelp2 ~ h2b | bystandervalid  + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2bm <- felm(indhelp2 ~ h2b | bystandervalid  + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh2c  <- felm(indhelp2 ~ h2c | bystandervalid  + charac.2 + charac.4 | 0 | uniqueID, data=phonelong)
indh2cf <- felm(indhelp2 ~ h2c | bystandervalid  + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh2cm <- felm(indhelp2 ~ h2c | bystandervalid  + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))

stargazer(indh2af, indh2am, indh2bf, indh2bm, indh2cf, indh2cm,
          dep.var.caption = "Hijab vs native",
          dep.var.labels = c("Did an individual bystander help?"),
          type="text", 
          keep=c("h2", "h2a", "h2b", "h2c", "Constant"),
          add.lines = list(c("Bystander Gender", "Female", "Male", "Female", "Male", "Female", "Male"),
                           c("Message", "Progressive","Progressive","Regressive","Regressive", "Neutral", "Neutral")),
          keep.stat=c("n"),
          no.space=TRUE)


# Table A10: Progressive versus regressive attitude comparison by confederate type, 
# disaggregated by gender: individual level analysis
indh6f  <- felm(indhelp2 ~ h6  | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6m  <- felm(indhelp2 ~ h6  | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6af <- felm(indhelp2 ~ h6a | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6am <- felm(indhelp2 ~ h6a | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6bf <- felm(indhelp2 ~ h6b | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6bm <- felm(indhelp2 ~ h6b | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))
indh6cf <- felm(indhelp2 ~ h6c | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==1))
indh6cm <- felm(indhelp2 ~ h6c | bystandervalid + charac.2 + charac.4 | 0 | uniqueID, data=subset(phonelong, female==0))

stargazer(indh6af, indh6am, indh6bf, indh6bm, indh6cf, indh6cm,
          dep.var.caption = "Progressive versus regressive phone call",
          dep.var.labels = c("Did an individual bystander help?"),
          type="text", 
          keep=c("h6", "h6a", "h6b", "h6c", "Constant"),
          add.lines = list(c("Gender", "Female", "Male", "Female", "Male", "Female", "Male"),
                           c("Identity", "Hijab","Hijab","No Hijab","No Hijab", "Native", "Native")),
          keep.stat=c("n"),
          no.space=TRUE)


##################################
#### Cleaning the survey data ####
##################################

# recoding variables for analysis
merged$atheist <- ifelse(merged$religion.y=="keine Religion", 1, 0)
merged$christian <- ifelse(merged$religion.y=="protestantisch (evangelisch)" | merged$religion.y=="\tkatholisch", 1, 0)
merged$highedu <- ifelse(merged$educ=="\t Universitäts- oder Fachhochschulabschluss (Bachelorabschluss)" |
                           merged$educ=="\t Universitäts- oder Fachhochschulabschluss (Masterabschluss)" |
                           merged$educ=="Promotion" |
                           merged$educ=="\t Allgemeine oder fachgebundene Hochschulereife / Abitur", 1, 0) 


# generate weights for the weighted analysis

subset <- merged[which(merged$christian==1| merged$atheist==1), ]
sonly <- merged[which(merged$christian==1| merged$atheist==1), ]

table(merged$indhelp, merged$h6a)


merged$prob <- NA
merged$prob <- ifelse(merged$h6a==0 & merged$indhelp==0, 217/(217+162), merged$prob)
merged$prob <- ifelse(merged$h6a==0 & merged$indhelp==1, 162/(217+162), merged$prob)
merged$prob <- ifelse(merged$h6a==1 & merged$indhelp==0, 196/(196+192), merged$prob)
merged$prob <- ifelse(merged$h6a==1 & merged$indhelp==1, 192/(196+192), merged$prob)
hist(merged$prob)

merged$weights <- 1/merged$prob

subset1 <- merged[which(!is.na(merged$weights)), ]


# Table A11: H6A by religion (no weights)
indh6a  <- felm(indhelp~h6a | bystandervalid | 0 | uniqueID, data=subset(merged, !is.na(religion.y)))
indh6ac <- felm(indhelp~h6a | bystandervalid | 0 | uniqueID, data=subset(merged, christian==1))
indh6aa <- felm(indhelp~h6a | bystandervalid | 0 | uniqueID, data=subset(merged, atheist==1))

indh6afe  <- felm(indhelp~h6a | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(merged, !is.na(religion.y)))
indh6acfe <- felm(indhelp~h6a | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(merged, christian==1))
indh6aafe <- felm(indhelp~h6a | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(merged, atheist==1))


stargazer(indh6a, indh6afe, indh6ac, indh6acfe, indh6aa, indh6aafe,
          dep.var.caption = c("Progressive versus regressive message"),
          dep.var.labels = c("Did an individual offer help?"),
          type="text", 
          omit.stat = c("f"),
          add.lines = list(c("Sample", "Full Sample", "Full Sample","Christian","Christian","Not Religious","Not Religious"),
                           c("# of Bystander FE", "Yes", "Yes","Yes","Yes","Yes","Yes"),
                           c("Bystander Attribute FE", "No", "Yes", "No", "Yes", "No", "Yes")),
          keep.stat=c("n"))


# Table A12: H6A by religion (with weights)
subsetr <- merged[which(!is.na(merged$religion.y) & !is.na(merged$h6a) & !is.na(merged$weights)), ]
subset1 <- subset1[which(!is.na(subset1$weights)), ]
subset1c <-subset1[which(subset1$christian==1),]
subset1a <-subset1[which(subset1$atheist==1),]

indh6a  <- felm(indhelp~h6a | bystandervalid | 0 | uniqueID, weights=subsetr$weights, data=subsetr)

indh6ac <- felm(indhelp~h6a | bystandervalid | 0 | uniqueID, weights=subset1c$weights, data=subset1c)
indh6aa <- felm(indhelp~h6a | bystandervalid | 0 | uniqueID, weights=subset1a$weights, data=subset1a)

indh6afe  <- felm(indhelp~h6a | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, weights=subsetr$weights, data=subsetr)
indh6acfe <- felm(indhelp~h6a | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, weights=subset1c$weights, data=subset1c)
indh6aafe <- felm(indhelp~h6a | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, weights=subset1a$weights, data=subset1a)


stargazer(indh6a, indh6afe, indh6ac, indh6acfe, indh6aa, indh6aafe,
          dep.var.caption = c("Progressive versus regressive message"),
          dep.var.labels = c("Did an individual offer help?"),
          type="text", 
          omit.stat = c("f"),
          add.lines = list(c("Sample", "Full Sample", "Full Sample","Christian","Christian","Not Religious","Not Religious"),
                           c("# of Bystander FE", "Yes", "Yes","Yes","Yes","Yes","Yes"),
                           c("Bystander Attribute FE", "No", "Yes", "No", "Yes", "No", "Yes")),
          keep.stat=c("n"))


# Table A13: H6A by religion x gender (no weights)

subset <- merged[which(merged$christian==1| merged$atheist==1), ]

test0 <- felm(indhelp~h6a*atheist*female | 0 | 0 | uniqueID, data=subset(subset, female==1 | female==0))
test1 <- felm(indhelp~h6a*atheist*female | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(subset, female==0 | female==1))

testf0 <- felm(indhelp~h6a*atheist | 0 | 0 | uniqueID, data=subset(subset, female==1))
testm0 <- felm(indhelp~h6a*atheist | 0 | 0 | uniqueID, data=subset(subset, female==0))

testf1 <- felm(indhelp~h6a*atheist | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(subset, female==1))
testm1 <- felm(indhelp~h6a*atheist | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, data=subset(subset, female==0))

stargazer(test0, test1, testf0, testf1, testm0, testm1,
          dep.var.caption = c("Progressive versus regressive message"),
          dep.var.labels = c("Did an individual offer help?"),
          type="text", 
          omit.stat = c("f"),
          omit = c("Constant"),
          add.lines = list(c("Sample", "Full", "Full", "Female", "Female","Male","Male"),
                           c("# of Bystander FE", "Yes", "Yes","Yes","Yes", "Yes", "Yes"),
                           c("Bystander Attribute FE", "No", "Yes", "No", "Yes", "No", "Yes")),
          keep.stat=c("n"))


# Table A14: H6A by religion x gender (weights)
subset1 <- subset[which(!is.na(subset$weights)),]

test0 <- felm(indhelp~h6a*atheist*female | 0 | 0 | uniqueID, weights=subset1$weights, data=subset(subset1, female==1 | female==0))
test1 <- felm(indhelp~h6a*atheist*female | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, weights=subset1$weights, data=subset(subset1, female==0 | female==1))

subset1f <-subset1[which(subset1$female==1),]
subset1m <-subset1[which(subset1$female==0),]

testf0 <- felm(indhelp~h6a*atheist | 0 | 0 | uniqueID, weights=subset1f$weights, data=subset(subset1, female==1))
testm0 <- felm(indhelp~h6a*atheist | 0 | 0 | uniqueID, weights=subset1m$weights, data=subset(subset1, female==0))

testf1 <- felm(indhelp~h6a*atheist | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, weights=subset1f$weights, data=subset(subset1, female==1))
testm1 <- felm(indhelp~h6a*atheist | bystandervalid + charac.2 + charac.3 + charac.4 | 0 | uniqueID, weights=subset1m$weights, data=subset(subset1, female==0))

stargazer(test0, test1, testf0, testf1, testm0, testm1,
           dep.var.caption = c("Progressive versus regressive message"),
           dep.var.labels = c("Did an individual offer help?"),
           type="text", 
           omit.stat = c("f"),
           omit = c("Constant"),
           add.lines = list(c("Sample", "Full", "Full", "Female", "Female","Male","Male"),
                            c("# of Bystander FE", "Yes", "Yes","Yes","Yes", "Yes", "Yes"),
                            c("Bystander Attribute FE", "No", "Yes", "No", "Yes", "No", "Yes")),
           keep.stat=c("n"))


# Table A15: H6A by education among women (no weights)
testeduc01 <- felm(indhelp ~ h6a*highedu | 0 | 0 | uniqueID, data=subset(merged, female==1))
testeduc01l <- felm(indhelp ~ h6a | 0 | 0 | uniqueID, data=subset(merged, female==1 & highedu==0))
testeduc01h <- felm(indhelp ~ h6a | 0 | 0 | uniqueID, data=subset(merged, female==1 & highedu==1))

stargazer(testeduc01, testeduc01l, testeduc01h, 
          dep.var.caption = c("Progressive versus regressive message"),
          dep.var.labels = c("Did an individual offer help?"),
          type="text", 
          omit.stat = c("f"),
          add.lines = list(c("Sample Gender", "Female", "Female", "Female"),
                           c("Sample Education", "Full", "Low", "High")),
          keep.stat=c("n"))


# Table A16: H6A by education among women (weights)
subsete <- merged[which(!is.na(merged$weights) & !is.na(merged$highedu) & merged$female==1), ]
testeduc01 <- felm(indhelp ~ h6a*highedu | 0 | 0 | uniqueID, weights=subsete$weights, data=subsete)

subsetel <- subsete[which(subsete$highedu==0 & subsete$female==1), ]
subseteh <- subsete[which(subsete$highedu==1 & subsete$female==1), ]

testeduc01l <- felm(indhelp ~ h6a | 0 | 0 | uniqueID, weights=subsetel$weights, data=subsetel)
testeduc01h <- felm(indhelp ~ h6a | 0 | 0 | uniqueID, weights=subseteh$weights,data=subseteh)



stargazer(testeduc01, testeduc01l, testeduc01h, 
          dep.var.caption = c("Progressive versus regressive message"),
          dep.var.labels = c("Did an individual offer help?"),
          type="text", 
          omit.stat = c("f"),
          add.lines = list(c("Sample Gender", "Female", "Female", "Female"),
                           c("Sample Education", "Full", "Low", "High")),
          keep.stat=c("n"))


# Table A17: Lack of evidence on differential response/attrition in the post-treatment survey
# Balance on experimental conditions, individual level: Progressive vs Regressive message #

set.seed(1004)
library(Matching)
library(kableExtra)
library(dplyr)

# declaring covariates
covariates <- c("h6a", "bystander", "atheist", "christian", "female", "earphones", "below30", "native")
teststat <- c("mean.Tr", "mean.Co", "T pval")

sumstat <- merged[covariates]

mb_h6aind <- MatchBalance(h6a ~ female + atheist + christian + earphones + native, data=sumstat, match.out=NULL, nboots=5000)

# compiling balance statistics 
covariates <- c("female", "atheist", "christian", "earphones", "native")
mb_h6aind <- ebal::baltest.collect(mb_h6aind, var.names=covariates, after = FALSE)

# coercing into dataframe
mb_h6aind <- as.data.frame(mb_h6aind)
mb_h6aind <- mb_h6aind[teststat]
mb_h6aind$diffmeans <- mb_h6aind$mean.Tr - mb_h6aind$mean.Co

mb_h6aind <- mb_h6aind[, c(1,2,4,3)]

kable(mb_h6aind, "latex", booktabs=TRUE) %>%
  kable_styling(position="center")

summary(lm(h6a ~ female + atheist + christian + earphones + native, data=sumstat))


# Table A18: Help rates by bystander gender composition
w5b5 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==5 & bystandervalid==5)) # all women
w4b5 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==4 & bystandervalid==5))
w3b5 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==3 & bystandervalid==5))
w2b5 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==2 & bystandervalid==5))
w1b5 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==1 & bystandervalid==5))
w0b5 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==0 & bystandervalid==5)) # all men

w4b4 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==4 & bystandervalid==4)) # all women
w3b4 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==3 & bystandervalid==4))
w2b4 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==2 & bystandervalid==4))
w1b4 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==1 & bystandervalid==4))
w0b4 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==0 & bystandervalid==4)) # all men

w3b3 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==3 & bystandervalid==3)) # all women
w2b3 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==2 & bystandervalid==3))
w1b3 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==1 & bystandervalid==3))
w0b3 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==0 & bystandervalid==3)) # all men

w2b2 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==2 & bystandervalid==2)) # all women
w1b2 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==1 & bystandervalid==2))
w0b2 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==0 & bystandervalid==2)) # all men

w1b1 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==1 & bystandervalid==1)) # all women
w0b1 <- felm(indhelp ~ 1 | 0 | 0 | uniqueID, data=subset(phonelong, women==0 & bystandervalid==1)) # all men

stargazer(w5b5, w4b5, w3b5, w2b5, w1b5, w0b5,
          dep.var.caption = "Help Rates",
          dep.var.labels = c("Number of Women Bystanders in Iteration?"),
          type="text", 
          keep.stat=c("n"),
          no.space=TRUE)


stargazer(w4b4, w3b4, w2b4, w1b4, w0b4,
          dep.var.caption = "Help Rates",
          dep.var.labels = c("Number of Women Bystanders in Iteration?"),
          type="text", 
          keep.stat=c("n"),
          no.space=TRUE)


stargazer(w3b3, w2b3, w1b3, w0b3, 
          dep.var.caption = "Help Rates",
          dep.var.labels = c("Number of Women Bystanders in Iteration?"),
          type="text", 
          keep.stat=c("n"),
          no.space=TRUE)

stargazer(w2b2, w1b2, w0b2, 
          dep.var.caption = "Help Rates",
          dep.var.labels = c("Number of Women Bystanders in Iteration?"),
          type="text", 
          keep.stat=c("n"),
          no.space=TRUE)

stargazer(w1b1, w0b1,
          dep.var.caption = "Help Rates",
          dep.var.labels = c("Number of Women Bystanders in Iteration?"),
          type="text", 
          keep.stat=c("n"),
          no.space=TRUE)



# Table A19: Gender Spillovers (Iteration Level)
phonecall$womanpresent <- ifelse(phonecall$women>=1, 1, 0)
phonecall$manpresent <- ifelse(phonecall$men>=1, 1, 0)

menhelpw <- felm(menhelp~h2a*womanpresent | 0 | 0 | 0, data=phonecall)
womenhelpm <- felm(womenhelp~h2a*manpresent | 0 | 0 | 0, data=phonecall)


stargazer(menhelpw, womenhelpm,
          dep.var.caption = "Help Rates",
          dep.var.labels = c("Man help rates w/ woman present", "Woman help rates w/ man present"),
          type="text", 
          keep.stat=c("n"),
          no.space=TRUE)


# Table A20: Discrimination against Hijab Immigrants, Former West/East Germany
hvnw <- felm(anyhelp~h2 | 0 | 0 | 0,   data=subset(phonecall, region==1))
hvne <- felm(anyhelp~h2 | 0 | 0 | 0,   data=subset(phonecall, region==2))
hvn1w <- felm(anyhelp~h2a | 0 | 0 | 0, data=subset(phonecall, region==1))
hvn1e <- felm(anyhelp~h2a | 0 | 0 | 0, data=subset(phonecall, region==2))
hvn2w <- felm(anyhelp~h2b | 0 | 0 | 0, data=subset(phonecall, region==1))
hvn2e <- felm(anyhelp~h2b | 0 | 0 | 0, data=subset(phonecall, region==2))
hvn3w <- felm(anyhelp~h2c | 0 | 0 | 0, data=subset(phonecall, region==1))
hvn3e <- felm(anyhelp~h2c | 0 | 0 | 0, data=subset(phonecall, region==2))


stargazer(hvnw, hvne, hvn1w, hvn1e, hvn2w, hvn2e, hvn3w, hvn3e, 
          dep.var.caption = "Hijab versus native",
          dep.var.labels = c("Any help?"),
          type="text", 
          omit.stat = c("f"),
          add.lines = list(c("Message Type", "Pooled", "Pooled", "Progressive", "Progressive", "Neutral", "Neutral", "Regressive", "Regressive"),
                           c("Region", "West", "East", "West", "East", "West", "East", "West", "East", "West", "East")),
          keep.stat=c("n", "rsq"),
          no.space=TRUE)


# Table A21: Progressive vs Regressive Message Effects, Former West/East Germany
pvrw <-  felm(anyhelp~h6 | 0 | 0 | 0,   data=subset(phonecall, region==1))
pvre <-  felm(anyhelp~h6 | 0 | 0 | 0,   data=subset(phonecall, region==2))
pvr1w <- felm(anyhelp~h6a | 0 | 0 | 0, data=subset(phonecall, region==1))
pvr1e <- felm(anyhelp~h6a | 0 | 0 | 0, data=subset(phonecall, region==2))
pvr2w <- felm(anyhelp~h6b | 0 | 0 | 0, data=subset(phonecall, region==1))
pvr2e <- felm(anyhelp~h6b | 0 | 0 | 0, data=subset(phonecall, region==2))
pvr3w <- felm(anyhelp~h6c | 0 | 0 | 0, data=subset(phonecall, region==1))
pvr3e <- felm(anyhelp~h6c | 0 | 0 | 0, data=subset(phonecall, region==2))


stargazer(pvrw, pvre, pvr1w, pvr1e, pvr2w, pvr2e, pvr3w, pvr3e, 
          dep.var.caption = "Progressive vs Regressive Message",
          dep.var.labels = c("Any help?"),
          type="text", 
          omit.stat = c("f"),
          add.lines = list(c("Region", "West", "East", "West", "East", "West", "East", "West", "East", "West", "East")),
          keep.stat=c("n", "rsq"),
          no.space=TRUE)



