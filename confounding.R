#Confounding
dataset <- read.csv(file.choose())

dim(dataset)

names(dataset)

dataset[1:3,]

dataset$Sex <- as.factor(dataset$Sex)

summary(dataset)

#Multi linear regression (Unadjusted)
mode <- lm(Weight ~ Sex, data = dataset)
mode$coefficients
summary(mode)
#intercept:when the sex = 0 (Female) the expected weight = 29.47kg
#Buck weight = 29.45 + 5.15 = 34.6kg
#The weight of Male (sex =1) goat is 5.15kg greater than female weight
#p-value < 0.05
#R Squared = 0.145 (The dataset gives 15% of the analyse which is very low)

#Multi Linear Regression (Adjusted Age)
modeAge <- lm(Weight ~ Sex + Age, data = dataset)
modeAge$coefficients
summary(modeAge)
#intercept:when the sex = 0 (Female) the expected weight = 14.68kg
#The weight of Male (sex =1) goat is 4.18kg greater than female weight
#When Age increase by 1 unit weight increase by 7.38kg
#p-value < 0.05
#R Squared = 0.78 (The dataset gives 78% of the analyse which is High)


#Multi Linear Regression (Adjusted Height)
modeHeight <- lm(Weight ~ Sex + Height, data = dataset)
summary(modeHeight)

#The weight of Male (sex =1) goat is 1.34kg greater than female weight
#When Height increase by 1cm weight increase by 0.86kg
#p-value < 0.05
#R Squared = 0.79 (The dataset gives 79% of the analyse which is High)

#Multi Linear Regression (Adjusted BodyLength)
modeBodyLength <- lm(Weight ~ Sex + BodyLength, data = dataset)
summary(modeBodyLength)

#The weight of Male (sex =1) goat is 1.19kg greater than female weight
#When BodyLength increase by 1cm weight increase by 0.71kg
#p-value < 0.05
#R Squared = 0.78 (The dataset gives 78% of the analyse which is High)

#Multi Linear Regression (Adjusted ChestGirth)
modeChestGirth <- lm(Weight ~ Sex + ChestGirth, data = dataset)
summary(modeChestGirth)

#The weight of Male (sex =1) goat is 0.64kg greater than female weight
#When ChestGirth increase by 1cm weight increase by 0.75kg
#p-value < 0.05
#R Squared = 0.84 (The dataset gives 84% of the analyse which is Very high)

modeFinal <- lm(Weight ~ Sex + Age + Height + BodyLength + ChestGirth, data = dataset)
summary(modeFinal)

#When Age increase by 1 unit weight increase by 1.3kg
#When Height increase by 1cm weight increase by 0.2kg
#When BodyLength increase by 1cm weight increase by 0.1kg
#When ChestGirth increase by 1cm weight increase by 0.4kg
#R Squared = 0.91 (The dataset gives 91% of the analyse which is Extremely high)

#Comparison between crude and fully adjusted models
beta_unadj <- coef(mode)["Sex1"]
beta_adj <- coef(modeFinal)["Sex1"]

((beta_unadj - beta_adj)/beta_unadj)*100

#The estimated effect of Sex changed from 5.15 kg to 0.84 kg after adjustment, 
#representing an 83.7% reduction.