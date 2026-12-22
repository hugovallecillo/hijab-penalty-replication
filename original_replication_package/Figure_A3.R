###########################
# Code to Replicate Figure A3
# ALLBUS Data (1980-2016) #
# German Women on Equality#
###########################

## Source:
# Allerbeck, Klaus, Allmendinger, Jutta, 
# Andreß, Hans-Jürgen, Bauernschuster, Stefan, 
# Bürklin, Wilhelm, Diekmann, Andreas, Feger, Hubert, . . . (2018). 
# Allgemeine Bevölkerungsumfrage der Sozialwissenschaften ALLBUS - 
# Kumulation 1980-2016 GESIS Datenarchiv, Köln. 
# ZA4586 Datenfile Version 1.0.0, 
# https://doi.org/10.4232/1.13029. 
# Last retrieved 04/03/2020. 


##### Preperation #####

# clear workspace
rm(list = ls())

# packages 
if(!require(tidyverse)){
  install.packages("tidyverse")
  library(tidyverse)
}
if(!require(haven)){
  install.packages("haven")
  library(haven)
}
if(!require(survey)){
  install.packages("survey")
  library(survey)
}
if(!require(ggplot2)){
  install.packages("ggplot2")
  library(ggplot2)
}
if(!require(RColorBrewer)){
  install.packages("RColorBrewer")
  library(RColorBrewer)
}

# set working directory if needed 
#setwd("")


# Load Dataset 1980 - 2016
ALLBUS <- read_dta(file = "ZA4586_v1-0-0.dta") 

# Select relevant variables 
ALLBUS <- ALLBUS %>% 
  select(year, respid, wghtptew, sex, german, fr04a)


##### Add Weights #####

# Specify a survey design object including wghtptew variable
# to account for east - west inbalance and household vs. individual interviews
hist(ALLBUS$wghtptew, freq = F)

# Problem: survey design object needs to transformed back to df
# Solution: round weights, necessary otherwise final data set wouldn't be useful for estimates of uncertainty
# Source: https://stackoverflow.com/questions/55580285/how-to-convert-svyrep-design-to-a-data-frame
ALLBUS$rounded_weights <- round(ALLBUS$wghtptew)

# add weights (survey package required)
d <- ALLBUS[ unlist( mapply( rep , seq( nrow( ALLBUS ) ) , ALLBUS$rounded_weights ) ) , ]
sum( ALLBUS$rounded_weights ) == nrow( d )

# check whether transformation worked 
# example variable german 
table(d$german)
table(ALLBUS$german)


##### Select Only German Female Population #####

## create subset only with people with German citizenship  
# only relevant for variables where Data is available before 1991
d <- d %>% filter(german == 1)

# Only female population 
d <- d %>% filter(sex == 2)


##### Rescale Outcome Variable ##### 

# fr04a
d <- d %>% 
  mutate(fr04a_rescaled = case_when(fr04a == 1 ~ 1,
                                    fr04a == 2 ~ 1,
                                    fr04a == 3 ~ 0,
                                    fr04a == 4 ~ 0))
table(d$fr04a)  
table(d$fr04a_rescaled)


##### Plot ##### 

pd <- position_dodge(0.1)
figure_a3 <- d %>% 
  group_by(year) %>% 
  filter_at(c("year", "fr04a_rescaled"), ~!is.na(.x)) %>% 
  mutate(fr04a_mean = mean(fr04a_rescaled, na.rm = T)) %>% 
  ggplot() +
  geom_point(aes(year, 100*fr04a_mean), size=1.3) +
  geom_line(aes(year, 100*fr04a_mean)) +
  theme(axis.text.y=element_text(colour = "gray30", size=11), axis.ticks.y=element_blank()) +
  theme(axis.text.x=element_text(colour = "gray30", size=11), axis.ticks.x=element_line(colour="gray30")) +
  theme_minimal() +
  scale_x_continuous(breaks = c(1980, 1984, 1988, 1992, 1996, 2000, 2004, 2008, 2012, 2016)) +
  ylim(0,100)  
figure_a3 <- figure_a3 + 
  scale_color_manual(name = "Groups") + 
  ggtitle(" ") +
  ylab("Share of Women Agreeing (%)") +
  xlab("Year")
pdf("figure_a3.pdf", width = 6, height = 4.5)
print(figure_a3)
dev.off()

