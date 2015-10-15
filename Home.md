setwd("H:/Projects/Coursera/05_reproducible/project1")

df <- read.csv("activity.csv")
summary(df)

library(plyr)

#Mean Total Number of Steps
freq_steps <- ddply(df, ~date, summarise, total_steps=sum(as.numeric(as.character(steps)),na.rm=T))
hist(freq_steps$total_steps)

summary(freq_steps$total_steps)
mean(freq_steps$total_steps, na.rm=T)
median(freq_steps$total_steps, na.rm=T)

#Average Daily Activity Pattern
freq_interval <- ddply(df, ~interval, summarise, mean=mean(as.numeric(as.character(steps)),na.rm=T))
plot(freq_interval$interval, freq_interval$mean, type="l")

max(freq_interval$mean)
which.max(freq_interval[,2])

freq_interval[max(freq_interval$mean), ]

#