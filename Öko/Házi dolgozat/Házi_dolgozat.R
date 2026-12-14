setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko/Házi dolgozat")

#import
career_success <- read.csv("education_career_success.csv")

#kiválasztjuk a releváns változókat
career_success <- career_success[,2:14]

#faktorrá alakítás
career_success$Gender <- as.factor(career_success$Gender)
career_success$Field_of_Study <- as.factor(career_success$Field_of_Study)

#adattisztítás
summary(career_success)
boxplot(career_success$Starting_Salary)
#nincsenek outlierek

#ábrák
library(ggplot2)
library(corrplot)
png("histogram_salary.png", width = 800, height = 600)
ggplot(career_success, aes(x=Starting_Salary))+geom_histogram()+theme_minimal()
dev.off()

corrplot(cor(career_success[,c(1,3,4,5,7,8,9,10,11,12,13)]),method="color")

#nem normális az eloszlás, több móduszú
modell <- lm(Starting_Salary~.,data=career_success)
summary(modell)