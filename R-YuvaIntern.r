data <- read.csv("C:\\Users\\Dell\\Downloads\\train.csv")
View(data)
head(data)
dim(data)
names(data)
str(data)
summary(data)
colSums(is.na(data))
sum(is.na(data))
data[is.na(data$Age),]
data[is.na(data$Embarked),]

missing_percent <- colSums(is.na(data)) /
  nrow(data)*100
missing_percent

data$Age[is.na(data$Age)] <-
median(data$Age, na.rm = TRUE)

mode_value<-
names(sort(table(data$Embarked),
decreasing = TRUE))[1]

data$Embarked[is.na(data$Embarked)]<-
  mode_value

median_age <- median(data$Age, na.rm = TRUE)

data$Age[is.na(data$Age)] <- median_age
colSums(is.na(data))
sum(is.na(data))

colSums(is.na(data))
sum(is.na(data))
sum(duplicated(data))
str(data)
table(data$Sex)
table(data$Embarked)
table(data$Pclass)
sum(data$Cabin == "",na.rm = TRUE)
sum(is.na(data$Cabin))

data$Cabin[data$Cabin == ""]<- NA
sum(is.na(data$Cabin))

data$Cabin <- ifelse(is.na(data$Cabin),
"Unknown",data$Cabin)
table(data$Cabin,useNA = "ifany")

sum(is.na(data$Age))
sum(is.na(data$Embarked))

sum(duplicated(data))
summary(data)
str(data)
table(data$Survived)
table(data$Sex)
table(data$Sex, data$Survived)
prop.table(table(data$Sex, data$Survived),1)*100
table(data$Pclass, data$Survived)

aggregate(Survived ~ Pclass,data = data, mean)
prop.table(table(data$Survived))* 100
table(data$Embarked, data$Survived)
write.csv(data, "cleaned_train.csv", row.names = FALSE)
file.exists("cleaned_train.csv")

boxplot(data$Age, main = "Age Outliers")

data$Age_norm <- (data$Age - min(data$Age)) / (max(data$Age) - min(data$Age))
data$Fare_norm <- (data$Fare - min(data$Fare)) / (max(data$Fare) - min(data$Fare))

data$Sex_encoded <- as.numeric(factor(data$Sex))
data$Embarked_encoded <- as.numeric(factor(data$Embarked))

barplot(table(data$Survived),
        main = "Survival Count",
        xlab = "Survived",
        ylab = "Number of Passengers")

cor(data[, c("Survived", "Pclass", "Age", "SibSp", "Parch", "Fare")])

write.csv(data, "final_cleaned_train.csv", row.names = FALSE)

