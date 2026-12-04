#setup
library(tidyverse)
set.seed(222)

#read in data
OregonCOND <- read.csv("data/OR_COND.csv")

#there are a frankly obscene number of columns available, as well as many other tables that can be joined. Pulling identifying plot information, inventory year, owernship information, forest type, stand age, stand origin (planted or natural), disturbance, and live basal area
OregonCOND <- OregonCOND[ ,c("PLT_CN", "INVYR", "COND_STATUS_CD", "OWNCD", "OWNGRPCD", "FORTYPCD", "STDAGE", "STDORGCD", "DSTRBCD1", "BALIVE")]

#loading OR_PLOT.csv to attach elevation and lat/long
OregonPLOT <- read.csv("data/OR_PLOT.csv")

#filter identifying column, column to connect to previous sampling, and elevation, lat/long
OregonPLOT <- OregonPLOT[ , c("CN", "PREV_PLT_CN", "LAT", "LON", "ELEV")]

#PLT_CN in COND joins onto CN in PLOT, so renaming to make join easier
OregonPLOT <- OregonPLOT |>
  mutate(PLT_CN = CN)

#joining two tables by PLT_CN
OregonFIA <- left_join(OregonCOND, OregonPLOT, by = "PLT_CN")

#selecting only forested plots. COND_STATUS_CD other than 1 indicates that the plot is not entirely forested, and we will excluded. Filters approximately half of plots
OregonFIA <- filter(OregonFIA, COND_STATUS_CD == 1)

#ownership classes are numbers for now. Converting to characters to classify ownerships
OregonFIA$OWNCD <- as.character(OregonFIA$OWNCD)

#Classify ownership
OregonFIA <- OregonFIA |>
  mutate(Ownership = case_when(OWNCD %in% c(11, 12, 13) ~ "USFS",
    OWNCD %in% c(21, 22, 23) ~ "DOI",
    OWNCD %in% c(24, 25) ~ "Other Federal",
    OWNCD %in% 31 ~ "State",
    OWNCD %in% c(32, 33) ~ "Other",
    OWNCD %in% 46  ~ "Private"
  ))

count(OregonFIA, Ownership)

#Saving as .csv to output folder
write_csv(OregonFIA, "output/CleanOregonFIA.csv")

