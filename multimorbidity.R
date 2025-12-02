###### NEW VARIABLE ABOUT HYPERTENSION ######

#syst_piesh>=140 mmHg or
#diast_piesh>=90 mmHg or
#syst_piesh-->normal + trt_htn==1

heartage$hyper_final=ifelse(heartage$e_pieseis_average_a<140 & heartage$e_pieseis_average_b<90 & is.na(heartage$trt_htn),NA,
                            ifelse(heartage$e_pieseis_average_a>=140 |
                                     heartage$e_pieseis_average_b>=90 |
                                     (heartage$e_pieseis_average_a<140 & heartage$trt_htn=="Yes"),1,0))
var_label(heartage$hyper_final)="Υπερτασικός με βάση τα μετρήσιμα χαρακτηριστικά"
#143 missing


###### NEW VARIABLE ABOUT DYSLIPIDEMIA ######

#total chol >240 mg/dL
#HDL<35 mg/dL
#trigl>200 mg/dL
#normal values + treatment for dyslipidemia

heartage$dyslip=ifelse(is.na(heartage$chol) & is.na(heartage$hdl) & is.na(heartage$trigl),NA,
                       ifelse(heartage$chol>240 | heartage$hdl<35 | heartage$trigl>200,1,0))
var_label(heartage$dyslip)="Δυσλιπιδαιμία"



###### NEW VARIABLE ABOUT MULTIMORBIDITY ######

#---1st way: lab verified sample---#

# >=2 apo final_diab, hyper_final, dyslip, depressed, stress

heartage$final_diab=1*(heartage$final_diab=="Yes")
heartage$stress=1*(heartage$stress=="Yes")
heartage$depressed=1*(heartage$depressed=="Yes")

#heartage$LABVER=ifelse(!is.na(heartage$final_diab) & !is.na(heartage$hyper_final) & !is.na(heartage$dyslip),1,0)

#heartage$numcond=ifelse(heartage$LABVER==1,heartage$final_diab+heartage$hyper_final+heartage$dyslip+heartage$depressed+heartage$stress,NA)
#var_label(heartage$numcond)="Αριθμός (μετρήσιμων) νοσημάτων"
#freq(heartage$numcond)
sum(heartage$final_diab+heartage$stress+heartage$depressed+heartage$hyper_final+heartage$dyslip>=2,na.rm = T)
sum(is.na(heartage$final_diab+heartage$stress+heartage$depressed+heartage$hyper_final+heartage$dyslip))

#heartage$multimorbidity=ifelse(is.na(heartage$numcond),NA,
#                               ifelse(heartage$numcond>=2,1,0))
#var_label(heartage$multimorbidity)="Πολυνοσηρότητα (από μετρήσιμες μεταβλητές)"

heartage$multimorbidity=ifelse(is.na(heartage$final_diab+heartage$stress+heartage$depressed+heartage$hyper_final+heartage$dyslip),NA,
                         ifelse(heartage$final_diab+heartage$stress+heartage$depressed+heartage$hyper_final+heartage$dyslip>=2,1,0))

heartage$multimorbidity=factor(heartage$multimorbidity,levels = c(0,1),labels=c("No","Yes"))
var_label(heartage$multimorbidity)="Πολυνοσηρότητα (από μετρήσιμες μεταβλητές)"


#---2nd way: self reported sample---#

freq(heartage$cancer)
freq(heartage$lemphoma)
sum(is.na(heartage$cancer) & is.na(heartage$lemphoma))

heartage$lemcancer=ifelse(is.na(heartage$cancer) & is.na(heartage$lemphoma),NA,
                          ifelse((heartage$cancer=="Yes" & !is.na(heartage$cancer)) | (heartage$lemphoma=="Yes" & !is.na(heartage$lemphoma)),1,0))

heartage$cvd=ifelse(is.na(heartage$myocardial) & is.na(heartage$bypass) & is.na(heartage$coronary) & is.na(heartage$stroke),NA,
                    ifelse((heartage$myocardial=="Yes" & !is.na(heartage$myocardial)) | (heartage$bypass=="Yes" & !is.na(heartage$bypass)) | (heartage$coronary=="Yes" & !is.na(heartage$coronary)) | (heartage$stroke=="Yes" & !is.na(heartage$stroke)),1,0))

heartage$thyro=1*(heartage$thyro=="Yes")
heartage$osteoporosis=1*(heartage$osteoporosis=="Yes")
heartage$sleep_apnoea=1*(heartage$sleep_apnoea=="Yes")

heartage$multimorbidity_plus=ifelse(is.na(heartage$final_diab+heartage$hyper_final+heartage$dyslip+heartage$thyro+heartage$lemcancer+heartage$stress+heartage$depressed+heartage$cvd+heartage$osteoporosis+heartage$sleep_apnoea),NA,
                                    ifelse(heartage$final_diab+heartage$hyper_final+heartage$dyslip+heartage$thyro+heartage$lemcancer+heartage$stress+heartage$depressed+heartage$cvd+heartage$osteoporosis+heartage$sleep_apnoea>=2,1,0))

heartage$multimorbidity_plus=factor(heartage$multimorbidity_plus,levels = c(0,1),labels=c("No","Yes"))
var_label(heartage$multimorbidity_plus)="Πολυνοσηρότητα συμπεριλαμβανομένων των αυτοαναφορών"







