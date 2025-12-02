#FRS for females and males

heartage$gender=1*(heartage$gender=="female")
heartage$tobacco=1*(heartage$tobacco=="Smoker")
heartage$trt_htn=1*(heartage$trt_htn=="Yes")


heartage$FRS=NA
for (i in 1:length(heartage$trt_htn)) {
  if (is.na(heartage$trt_htn[i])) {
    heartage$FRS[i]=NA
  } else if (heartage$trt_htn[i]==0) {
    if (heartage$gender[i]==0) {
      heartage$FRS[i]=1-0.88936^exp(
        3.061178*log(heartage$age[i])
        +1.12370*log(heartage$chol[i])
        -0.93263*log(heartage$hdl[i])
        +1.93303*log(heartage$e_pieseis_average_a[i])
        +0.65451*heartage$tobacco[i]
        +0.57367*heartage$final_diab[i]
        -23.9802)
    } else {
      heartage$FRS[i]=1-0.95012^exp(
        2.32888*log(heartage$age[i])
        +1.20904*log(heartage$chol[i])
        -0.70833*log(heartage$hdl[i])
        +2.76157*log(heartage$e_pieseis_average_a[i])
        +0.52873*heartage$tobacco[i]
        +0.69154*heartage$final_diab[i]
        -26.1931)
    }
  } else if (heartage$trt_htn[i]==1) {
    if (heartage$gender[i]==0) {
      heartage$FRS[i]=1-0.88936^exp(
        3.061178*log(heartage$age[i])
        +1.12370*log(heartage$chol[i])
        -0.93263*log(heartage$hdl[i])
        +1.99881*log(heartage$e_pieseis_average_a[i])
        +0.65451*heartage$tobacco[i]
        +0.57367*heartage$final_diab[i]
        -23.9802)
    } else {
      heartage$FRS[i]=1-0.95012^exp(
        2.32888*log(heartage$age[i])
        +1.20904*log(heartage$chol[i])
        -0.70833*log(heartage$hdl[i])
        +2.82263*log(heartage$e_pieseis_average_a[i])
        +0.52873*heartage$tobacco[i]
        +0.69154*heartage$final_diab[i]
        -26.1931)
    }
  }
}
var_label(heartage$FRS)="Framingham Risk Score"

summary(heartage$FRS)



#Heart age for males and females


#συστολική πίεση=125 mm Hg απουσία αντιϋπερτασικής αγωγής
#ολική χοληστερόλη=180mg/dL
#HDL χοληστερόλη=45mg/dL
#το άτομο να μην καπνίζει
#να μην είναι διαβητικός 


heartage$heart_age=NA
for (i in 1:length(heartage$FRS)) {
  if (is.na(heartage$FRS[i])) {
    heartage$heart_age[i]=NA
  } 
  else {
    if (heartage$gender[i]==0) {
      heartage$heart_age[i]=exp((1/3.061178)*log(log(1-heartage$FRS[i])/log(0.88936))+4.038253)
    }
    else if (heartage$gender[i]==1) {
      heartage$heart_age[i]=exp((1/2.32888)*log(log(1-heartage$FRS[i])/log(0.95012))+3.983569)
    }
  }
}
var_label(heartage$heart_age)="Ηλικία της καρδιάς"

summary(heartage$heart_age)


missing_heartage <- data.frame(chol = heartage[which(is.na(heartage$heart_age)), "chol"],
                               hdl = heartage[which(is.na(heartage$heart_age)), "hdl"],
                               piesh = heartage[which(is.na(heartage$heart_age)), "e_pieseis_average_a"],
                               tobacco = heartage[which(is.na(heartage$heart_age)), "tobacco"],
                               diab = heartage[which(is.na(heartage$heart_age)), "final_diab"],
                               age = heartage[which(is.na(heartage$heart_age)),"age"],
                               gender = heartage[which(is.na(heartage$heart_age)),"gender"],
                               trt_hyper = heartage[which(is.na(heartage$heart_age)),"trt_htn"])
colSums(is.na(missing_heartage))

#deviation between heart age and real age

heartage$diff_age=heartage$heart_age - heartage$age
summary(heartage$diff_age)
var_label(heartage$diff_age)="Απόκλιση μεταξύ της ηλικίας της καρδιάς και της πραγματικής ηλικίας"

sum(heartage$diff_age<0,na.rm = TRUE) 
table(heartage$age_gr,heartage$diff_age<0)
