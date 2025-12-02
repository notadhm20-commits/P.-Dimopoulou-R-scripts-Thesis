#bmi, continuous variable

summary(heartage$e_height_value)
heartage$bmi=heartage$e_weight_value/((heartage$e_height_value/100)^2)

#bmi, categorical variable

heartage$bmi_cat=ifelse(is.na(heartage$bmi),NA,
                        ifelse(heartage$bmi<25,0,
                               ifelse(heartage$bmi>=25 & heartage$bmi<30,1,2)))
heartage$bmi_cat=factor(heartage$bmi_cat,levels = 0:2,labels = c("Normal","Overweight","Obese"))

#waistline/height, ratio

summary(heartage$e_waist_value)
heartage$waist.height=heartage$e_waist_value/heartage$e_height_value

heartage$waist.height_cat=ifelse(is.na(heartage$waist.height),NA,
                                       ifelse(heartage$waist.height<0.5,0,
                                              ifelse(heartage$waist.height>=0.5 & heartage$waist.height<0.6,1,2)))
heartage$waist.height_cat=factor(heartage$waist.height_cat,levels = 0:2,labels = c("Normal","Overweight","Obese"))

#waistline, categorical variable

heartage$waist_cat=NA
for (i in 1:length(heartage$e_waist_value)) {
  if (is.na(heartage$e_waist_value[i])) {
    heartage$waist_cat[i]=NA
  } else if (heartage$gender[i]=="male") {
    if (heartage$e_waist_value[i]<94) {
      heartage$waist_cat[i]=0
    } else if (heartage$e_waist_value[i]>=94 & heartage$e_waist_value[i]<102) {
      heartage$waist_cat[i]=1
    } else {heartage$waist_cat[i]=2}
  } else if (heartage$gender[i]=="female") {
    if (heartage$e_waist_value[i]<80) {
      heartage$waist_cat[i]=0
    } else if (heartage$e_waist_value[i]>=80 & heartage$e_waist_value[i]<88) {
      heartage$waist_cat[i]=1
    } else {heartage$waist_cat[i]=2}
  }
}

freq(heartage$waist_cat)

heartage$waist_cat=factor(heartage$waist_cat,levels = 0:2,labels = c("Normal","Overweight","Obese"))
var_label(heartage$waist_cat)="Waistline categories"

#obesity, categorical variable
heartage$obesity=ifelse(is.na(heartage$waist.height_cat) & is.na(heartage$bmi_cat) & is.na(heartage$waist_cat),NA,
                        ifelse((heartage$waist.height_cat=="Obese" & !is.na(heartage$waist.height_cat)) | (heartage$waist_cat=="Obese" & !is.na(heartage$waist_cat)) | (heartage$bmi_cat=="Obese" & !is.na(heartage$bmi_cat)),0,1))
heartage$obesity=factor(heartage$obesity,levels = c(0,1),labels = c("Obese","Not obese"))
