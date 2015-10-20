setwd("H:/Projects/Coursera/05_reproducible/project2")

df <- read.csv("repdata_data_StormData.csv")


#Your data analysis must address the following questions:
  
#Across the United States, which types of events (as indicated in the EVTYPE variable) are most harmful
#with respect to population health?

#Across the United States, which types of events have the greatest economic consequences?

summary(df)

x<-data.frame(table(df$EVTYPE))


library(dplyr)
remove.packages(dplyr)

library(plyr)

freq_event <- ddply(df, .(EVTYPE), summarize, evt_tot = sum(INJURIES))

freq_event1 <- order(freq_event, evt_tot)
