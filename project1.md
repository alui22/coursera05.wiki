setwd("H:/Projects/Coursera/05_reproducible/project1")
setwd("C:/Users/Anthony/Documents/Coursera/05_reproducible")


df <- read.csv("activity.csv")
summary(df)

library(plyr)

#Mean Total Number of Steps
freq_step <- ddply(df, ~date, summarise, total_steps=sum(as.numeric(as.character(steps)),na.rm=F))
hist(freq_step$total_steps)

summary(freq_step$total_steps)
mean(freq_step$total_steps, na.rm=T)
median(freq_step$total_steps, na.rm=T)

#Average Daily Activity Pattern
freq_interval <- ddply(df, ~interval, summarise, mean=mean(as.numeric(as.character(steps)),na.rm=T))
plot(freq_interval$interval, freq_interval$mean, type="l")

max_val <- tail(freq_interval[order(freq_interval$mean),], 1) #Interval 835 is the max average steps.


#Imputing Missing Values

sum(is.na(df$steps))
freq_step1 <- ddply(df, ~date, summarise, total_steps=sum(as.numeric(as.character(steps)),na.rm=T))
hist(freq_step1$total_steps)

diff_mean <- mean(freq_steps$total_steps, na.rm=T)-mean(freq_step1$total_steps)
diff_median <- median(freq_step$total_steps, na.rm=T)-median(freq_step1$total_steps)


#Diff weekday weekend
df$weekday <- weekdays(as.Date(df$date))
df$week[df$weekday == "Monday" | df$weekday == "Tuesday"| df$weekday == "Wednesday"| df$weekday == "Thursday"| df$weekday == "Friday"] <- "weekday"
df$week[df$weekday == "Saturday" | df$weekday == "Sunday"] <- "weekend"
str(df)
summary(df)
sum(is.na(df$weekday))
table(df$weekday)
table(df$week)


library(lattice)
attach(mtcars)

df$weekday <- weekdays(as.Date(df$date))
df$week[df$weekday == "Monday" | df$weekday == "Tuesday"| df$weekday == "Wednesday"| df$weekday == "Thursday"| df$weekday == "Friday"] <- "weekday"
df$week[df$weekday == "Saturday" | df$weekday == "Sunday"] <- "weekend"

test<- ddply(df, .(interval,week), summarise, mean=mean(as.numeric(as.character(steps)),na.rm=T))

table(test$week)

xyplot(as.numeric(as.character((test$mean))) ~ test$interval | as.factor(test$week), type="l", layout=c(1,2), xlab="interval", ylab="steps")



?ddply
