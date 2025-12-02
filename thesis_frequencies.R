#dataset me metrhseis aimatos

#variables: hba1,glycose,chol,hdl,ldl,trigl,alt,ggt
blooddata1=data.frame(heartage$HbA1c,heartage$glycose,heartage$chol,heartage$hdl,heartage$ldl,heartage$trigl,heartage$alt,heartage$ggt)


#posoi edwsan aima
heartage$blood=ifelse(rowSums(is.na(blooddata1))==length(blooddata1),0,1)
heartage$blood=factor(heartage$blood,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$blood)="Έχουν δώσει αίμα"
blooddata1=cbind(blooddata1,heartage$blood)


#posa atoma exoun toulaxiston 1 metrhsh
table(heartage$blood) #4439 άτομα έχουν δώσει αίμα, δηλαδή έχουν τουλ. 1 μέτρηση


#posoi apo autous pou exoun dwsei aima exoun metrhseis pieshs
heartage$syst_piesh=ifelse(is.na(heartage$e_pieseis_average_a),0,1)
heartage$syst_piesh=factor(heartage$syst_piesh,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$syst_piesh)="Λήψη μέτρησης συστολικής πίεσης"
freq(heartage$syst_piesh) #gia 4753 atoma exoume metrhsh pieshs
freq(heartage$blood)
table(heartage$syst_piesh,heartage$blood,exclude = NULL)
#4380 exoun metrhseis pieshs apo autous pou edwsan aima


#posoi eite exoun dwsei aima eite exoun ypertash
sum(heartage$blood=="Yes" | heartage$syst_piesh=="Yes",na.rm = TRUE)
#4812 atoma exoun ypertash h metrhsh aimatos


#tha paroume ta atoma ekeina pou exoun kai metrhsh aimatos kai metrhsh pieshs
heartage=heartage[heartage$syst_piesh=="Yes" & heartage$blood=="Yes",]


#posa atoma exoun diabhth

data1=data.frame(heartage$HbA1c,heartage$glycose,heartage$hours_n,heartage$reported_diabetes,heartage$ind_diab,heartage$emenoid)
summary(data1)
sum(is.na(heartage$glycose) & is.na(heartage$HbA1c)) #4 atoma den exoun kamia apo tis duo metrhseis
sum(!is.na(heartage$glycose) | !is.na(heartage$HbA1c)) # 4376 atoma exoun metrhsh eite `HbA1c` eite `glycose`
data1=data1[!is.na(heartage$glycose) | !is.na(heartage$HbA1c),]
names(data1)=c("HbA1c","glycose","hours_n","reported_diabetes","ind_diab","emenoid")

data1$glycose1=ifelse(data1$hours_n>=8,data1$glycose,NA)
var_label(data1$glycose1)="Γλυκόζη νηστείας για 8 ώρες και πάνω"
summary(data1$glycose1)
sum(data1$glycose1>=126,na.rm = TRUE) # 164 atoma exoun diabhth sumfwna me thn `glycose`
data1$diab1=ifelse(data1$glycose1>=126,1,0)
data1$diab1=factor(data1$diab1,levels = c(0,1),labels = c("No","Yes"))
var_label(data1$diab1)="Διαβητικοί με βάση την γλυκόζη νηστείας"
table(data1$diab1,exclude = NULL)

data1$diab2=ifelse(data1$HbA1c>=6.5,1,0)
data1$diab2=factor(data1$diab2,levels = c(0,1),labels = c("No","Yes"))
var_label(data1$diab2)="Διαβητικοί με βάση την τιμή της HbA1c"
table(data1$diab2,exclude = NULL) # 278 atoma exoun diabhth symfwna me thn `HbA1c`

table(data1$ind_diab,exclude = NULL) # 479 atoma exoun diabhth symfwna me thn `ind_diab`

table(data1$reported_diabetes,exclude = NULL) # 544 atoma exoun diabhth symfwna me thn `reported_diabetes`

data1$final_diab=ifelse(is.na(data1$diab1) & is.na(data1$diab2) & is.na(data1$ind_diab) & is.na(data1$reported_diabetes),NA,
                         ifelse((data1$diab1=="Yes" & !is.na(data1$diab1)) | (data1$diab2=="Yes" & !is.na(data1$diab2)) | (data1$ind_diab=="Yes" & !is.na(data1$ind_diab)) | (data1$reported_diabetes=="Yes" & !is.na(data1$reported_diabetes)),1,0))
data1$final_diab=factor(data1$final_diab,levels = c(0,1),labels = c("No","Yes"))
var_label(data1$final_diab)="Διαβητικός/ή"
table(data1$final_diab,exclude = NULL) # 614 exoun diabhth symfwna me ton orismo

heartage=merge(heartage,data1[,c("emenoid","final_diab")],by="emenoid",all.x = TRUE)

table(heartage$final_diab,exclude = NULL) # 4 missing (einai ta atoma pou den eixan oute metrhsh `glycose` oute `HbA1c`)


###### FINAL DATASET ######

heartage=heartage[heartage$age<=85,]
sum(is.na(heartage$hdl))
heartage=heartage[heartage$hdl>=20 | is.na(heartage$hdl),]
