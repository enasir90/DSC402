# HW2

# Question 1
df1 = data.frame(Name=c('James','Paul','Richards','Marico','Samantha','Ravi','Raghu',
                        'Richards','George','Ema','Samantha','Catherine'),
                 State=c('Alaska','California','Texas','North Carolina','California','Texas',
                         'Alaska','Texas','North Carolina','Alaska','California','Texas'),
                 Sales=c(14,24,31,12,13,7,9,31,18,16,18,14))

aggregate(df1$Sales, by=list(df1$State), FUN=sum)

library(dplyr)
df1 %>% group_by(State) %>% summarise(sum_sales = sum(Sales))

# Question 2
wc <- read.csv("WorldCupMatches.csv")

# 2a
nrow(wc)
ncol(wc)
dim(wc)

# 2b
summary(wc)

# 2c
length(unique(wc$City))

# 2d
mean(wc$Attendance, na.rm = TRUE)

# 2e
wc %>% group_by(Home.Team.Name) %>% summarise(total_goals = sum(Home.Team.Goals, na.rm = TRUE))

# 2f
avg_attendance <- wc %>% group_by(Year) %>% summarise(avg_attendance = mean(Attendance, na.rm = TRUE))
avg_attendance

# Question 3
met <- read.csv("metabolite.csv")

# 3a
met %>% group_by(Label) %>% summarise(count = n())

# 3b
colSums(is.na(met))

# 3c
met2 <- met[!is.na(met$Dopamine), ]

# 3d
met2$c4.OH.Pro[is.na(met2$c4.OH.Pro)] <- median(met2$c4.OH.Pro, na.rm = TRUE)

# 3e (Optional)
threshold <- nrow(met2) * 0.25
cols_to_drop <- names(which(colSums(is.na(met2)) > threshold))
cols_to_drop
met3 <- met2[, -which(names(met2) %in% cols_to_drop)]
