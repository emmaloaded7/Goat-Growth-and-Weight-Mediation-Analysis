#Mediator

dataset <- read.csv(file.choose())

dim(dataset)

names(dataset)

summary(dataset)

#The mediator here is the Body length
#Cause it influence the weight of the goat regardless of the age

#Linear Regression 
#Predict Weight with Age of the Goat
medA <- lm(Weight ~ Age, data = dataset)
summary(medA)
medA$coefficients
#When Age increase by 1 year the Weight of the goat increase by 7.65kg
#p-value < 0.05 which makes it significant
#R^2 = The model explains approximately 68.4% of the variation in goat weight.

#Linear Regression 
#Predict Weight with Body_Length of the Goat
medB <- lm(Weight ~ BodyLength, data = dataset)
summary(medB)
medB$coefficients
#When BodyLength increase by 1cm the Weight of the goat increase by 0.74kg
#p-value < 0.05 which makes it significant
#R^2 = The model explains approximately 77% of the variation in goat weight.

#Multi Linear Regression
#Predicting Weight With Age adjusting for BodyLength
medAB <- lm(Weight ~ Age + BodyLength, data = dataset)
summary(medAB)
medAB$coefficients
plot(medAB)
#When Age increase by 1 year the Weight of the goat increase by 2.82kg
#When BodyLength increase by 1cm the Weight of the goat increase by 0.52kg
#p-value < 0.05 which makes it significant
#R^2 = 0.79 means Age and BodyLength together explain approximately 79% of the 
#variation in goat weight.

#observed that the Age coefficient dropped from about 7.65 to 2.82 after adjusting for BodyLength.

#The coefficient of Age decreased substantially after BodyLength was included in the model (7.65 kg to 2.82 kg). 
#This suggests that BodyLength may partially mediate the relationship between Age and Weight. 
#Further mediation testing is required to confirm the indirect effect.

medBA <- lm(BodyLength ~ Age, data = dataset)
summary(medBA)
medBA$coefficients
#When Age increase by 1 year the BodyLength of the goat increase by 9.25cm
#p-value < 0.05 which makes it significant
#R^2 = 0.70 explain approximately 70% of the variation in goat BodyLength.

#Mediation testing for Height

medH <- lm(Weight ~ Height, data = dataset)
summary(medH)
medH$coefficients
#When Height increase by 1cm the Weight of the goat increase by 0.89kg
#p-value < 0.05 which makes it significant
#R^2 = The model explains approximately 78% of the variation in goat weight.

medAH <- lm(Weight ~ Age + Height, data = dataset)
summary(medAH)
medAH$coefficients
#When Age increase by 1 year the Weight of the goat increase by 2.34kg
#When Height increase by 1cm the Weight of the goat increase by 0.67kg
#p-value < 0.05 which makes it significant
#R^2 = 0.79 means Age and Height together explain approximately 79% of the 
#variation in goat weight.

#observed that the Age coefficient dropped from about 7.65 to 2.82 after adjusting for Height.

#The coefficient of Age decreased substantially after Height was included in the model (7.65kg to 2.35kg). 
#This suggests that Height may partially mediate the relationship between Age and Weight. 
