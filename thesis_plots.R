#hist for FRS
par(mfrow=c(1,2))
hist(heartage$FRS,breaks = 20,main = "Framingham Risk Score",xlab = "FRS%")
svyhist(~FRS,design = design,breaks = 20,xlab = "Framingham risk score (percentage)",probability = F)

hist(heartage[heartage$age_categ=="18-29",]$FRS,breaks=20)
hist(heartage[heartage$age_categ==">30",]$FRS,breaks=20)


#hist for heart_age
hist(heartage$heart_age,breaks = 20,main = "Heart age distribution",xlab="heart age")
svyhist(~heart_age,design = design,breaks = 20, probability = F)

qqnorm(heartage$heart_age)
qqline(heartage$heart_age)


#hist for diff_age
hist(heartage$diff_age,breaks = 30,main = "Distribution of deviation between heart age and real age",xlab="deviation between heart age real age")

qqnorm(heartage$diff_age)
qqline(heartage$diff_age)


#graphs for heart_age by gender
par(mfrow=c(1,2))
hist(heartage[heartage$gender=="male",]$heart_age,breaks = 20,xlab = "males' heart age",main = "Distribution for males' heart age")
hist(heartage[heartage$gender=="female",]$heart_age,breaks = 20,xlab = "females' heart age",main = "Distribution for females' heart age")

library(ggplot2)
ggplot(heartage, aes(x=gender, y=heart_age)) + geom_boxplot()

boxplot(heart_age~gender,data = heartage,ylab = "heart age")


#graphs for heart_age by age
hist(heartage[heartage$age_categ=="18-29",]$heart_age,breaks=20,xlab = "heart age for age 18-29",main = "Distribution for heart age when age=18-29")
hist(heartage[heartage$age_categ==">30",]$heart_age,breaks=20,xlab = "heart age for age >30",main = "Distribution for heart age when age>30")

ggplot(heartage, aes(x=age_gr, y=heart_age)) + geom_boxplot() + labs(x="categories of real age",y="heart age")


#graphs for heart_age by age and gender
ggplot(heartage, aes(x=age_gr, y=heart_age, fill=gender)) + geom_boxplot()

ggplot(heartage, aes(x=age, y=heart_age,colour = gender)) + 
  geom_point(size=0.8) +
  geom_smooth(se=F)

ggplot(heartage, aes(x=age, y=heart_age)) + 
     geom_point() +
     geom_smooth(colour="red",se=F)

#graphs for heart_age by gender and tobacco
heartage$tobacco=factor(heartage$tobacco,levels = c(0,1),labels = c("No smoker","Smoker"))

par(mfrow=c(2,2))
boxplot(heart_age~age_gr,heartage[heartage$gender=="female" & heartage$tobacco=="No smoker",],xlab = "Real age group (years)",ylab = "Heart age")
title("Female non-smokers")
abline(h=median(heartage[heartage$age_gr=="18-29" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="30-39" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="40-49" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="50-59" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="60-69" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="70+" & heartage$gender=="female",]$age),col="red")

boxplot(heart_age~age_gr,heartage[heartage$gender=="female" & heartage$tobacco=="Smoker",],xlab = "Real age group (years)",ylab = "Heart age")
title("Female smokers")
abline(h=median(heartage[heartage$age_gr=="18-29" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="30-39" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="40-49" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="50-59" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="60-69" & heartage$gender=="female",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="70+" & heartage$gender=="female",]$age),col="red")

boxplot(heart_age~age_gr,heartage[heartage$gender=="male" & heartage$tobacco=="No smoker",],xlab = "Real age group (years)",ylab = "Heart age")
title("Male non-smokers")
abline(h=median(heartage[heartage$age_gr=="18-29" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="30-39" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="40-49" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="50-59" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="60-69" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="70+" & heartage$gender=="male",]$age),col="red")

boxplot(heart_age~age_gr,heartage[heartage$gender=="male" & heartage$tobacco=="Smoker",],xlab = "Real age group (years)",ylab = "Heart age")
title("Male smokers")
abline(h=median(heartage[heartage$age_gr=="18-29" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="30-39" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="40-49" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="50-59" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="60-69" & heartage$gender=="male",]$age),col="red")
abline(h=median(heartage[heartage$age_gr=="70+" & heartage$gender=="male",]$age),col="red")
#τρέξε όλο τπ παραπάνω σύνολο εντολών μεταξύ των εντολών png("my_plot.png", width = 800, height = 1200) και dev.off() για να αποθηκευτεί με μεγαλύτερο ύψος


#graphs for deviation between heart age and real age
hist(heartage$diff_age,breaks = 20)

hist(heartage[heartage$age_categ=="18-29",]$diff_age,breaks = 20)
hist(heartage[heartage$age_categ==">30",]$diff_age,breaks = 20)

ggplot(heartage, aes(x=age, y=diff_age)) + 
  geom_point(colour="grey") +
  geom_smooth(colour="red",se=F) +
  xlab("real age") +
  ylab("deviation between heart age and real age")

#graphs for deviation between heart age and real age by gender
ggplot(heartage, aes(x=age, y=diff_age,colour = gender)) + 
  geom_point(size=0.8) +
  geom_smooth(se=F)

ggplot(heartage, aes(x=age_gr, y=diff_age, fill=gender)) +
  geom_boxplot() +
  xlab("real age group (years)") +
  ylab("deviation between heart age and real age")+theme_bw()


#graphs for deviation between heart age and real age by gender and tobacco
par(mfrow=c(2,2))
boxplot(diff_age~age_gr,heartage[heartage$gender=="female" & heartage$tobacco=="No smoker",],xlab = "Real age group (years)",ylab = "deviation = heart age - real age")
title("Female non-smokers")

boxplot(diff_age~age_gr,heartage[heartage$gender=="female" & heartage$tobacco=="Smoker",],xlab = "Real age group (years)",ylab = "deviation = heart age - real age")
title("Female smokers")

boxplot(diff_age~age_gr,heartage[heartage$gender=="male" & heartage$tobacco=="No smoker",],xlab = "Real age group (years)",ylab = "deviation = heart age - real age")
title("Male non-smokers")

boxplot(diff_age~age_gr,heartage[heartage$gender=="male" & heartage$tobacco=="Smoker",],xlab = "Real age group (years)",ylab = "deviation = heart age - real age")
title("Male smokers")


#plot about deviation by age,gender and smoking status
ggplot(heartage, aes(x = age, y = diff_age, 
                     linetype = interaction(gender, tobacco), 
                     group = interaction(gender, tobacco))) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = TRUE,
    level = 0.95,
    color = "black",      # Κοινό χρώμα για όλες τις γραμμές
    fill = "gray80",      # Κοινό χρώμα για όλα τα διαστήματα εμπιστοσύνης
  ) +
  labs(
    title = "Deviation by Age, Gender and Smoking Status",
    x = "real age",
    y = "deviation between heart age and real age",
    linetype = "Group"    # Ετικέτα για τη θρύλο
  ) +
  scale_linetype_manual(
    values = c("solid", "dashed", "dotted", "dotdash"),
    labels = c("Non smoking males","Non smoking females","Smoking males","Smoking females")
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.key.width = unit(1.5, "cm")  # Ευρύτερος χώρος για θρύλο
  )
