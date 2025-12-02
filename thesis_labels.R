library(haven)
heartage <- read_dta("Διπλωματική/data_heartage/data_heartage.dta")

heart_age_extra <- read_dta("Διπλωματική/data_heartage/heart_age_extra.dta")

###### DATASET ######
heartage=merge(heartage,heart_age_extra,by="emenoid")

remove(heart_age_extra)

library(labelled)
library(summarytools)

#the factor command sets NA for values not included in the `levels` 

heartage$urban=factor(heartage$urban,levels = c(1,2,3),labels = c("Αστικός","Ημιαστικός","Αγροτικός"))
var_label(heartage$urban)="Βαθμός αστικότητας"

heartage$age_gr=factor(heartage$age_gr,levels = c(0,1,2,3,4,5),labels = c("18-29","30-39","40-49","50-59","60-69","70+"))
var_label(heartage$age_gr)="Ηλικιακή ομάδα"

heartage$gender=factor(heartage$gender,levels = c(0,1),labels = c("male","female"))
var_label(heartage$gender)="Φύλο"

heartage$wedding=factor(heartage$wedding,levels = c(1,2,3,4),labels = c("Άγαμος/η","Έγγαμος/η","Χήρος/α","Διαζευγμένος/η"))
var_label(heartage$wedding)="Οικογενειακή Κατάσταση"

heartage$partners=factor(heartage$partners,levels = c(1,2),labels = c("Yes","No"))
var_label(heartage$partners)="Συμβίωση"

heartage$kids=factor(heartage$kids,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$kids)="Παιδιά"

heartage$nationality_greek=factor(heartage$nationality_greek,levels = c(0,1),labels = c("No","Yes"))
#auth h metavlhth den exei epejhghsh gia tis times 0 & 1, thewrhsa oti einai oxi & nai antistoixa
var_label(heartage$nationality_greek)="Εθνικότητα"

heartage$education=factor(heartage$education,levels = 1:9,labels = c("oxi dhmmotiko","dhmotiko","gymnasio","lykeio or TEE","IEK","TEI","Bachelor","Master","PhD"))
var_label(heartage$education)="Επίπεδο εκπαίδευσης"

heartage$job_status=factor(heartage$job_status,levels = 1:8,labels = c("Απασχολούμενος/η","Ανεργος/η","Σπουδαστής","Συνταξιούχος","Οικιακά","Μη εργαζόμενος (Αναπηρία)","Στρ. Θητεία","Άλλο"))
var_label(heartage$job_status)="Εργασιακή Κατάσταση"

heartage$worked_and_paid=factor(heartage$worked_and_paid,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$worked_and_paid)="Έμμισθη εργασία"

heartage$last_job_type=factor(heartage$last_job_type,levels = 1:3,labels = c("Μισθωτός/ή","Αυτοαπασχολούμενος/η","Βοηθός σε οικογενειακή επιχείρηση"))
var_label(heartage$last_job_type)="Τελευταία εργασία"

heartage$job_contract_type=factor(heartage$job_contract_type,levels = 1:5,labels = c("Προσωρινή σύμβαση εργασίας","Προσωρινή σύμβαση έργου","Μόνιμη σύμβαση εργασίας αορίστου χρόνου","Δημόσιος υπάλληλος","Σε διαθεσιμότητα"))
var_label(heartage$job_contract_type)="Εργασιακή σχέση"

heartage$full_time=factor(heartage$full_time,levels = c(1,2),labels = c("Πλήρους απασχόλησης","Μερικής απασχόλησης"))
var_label(heartage$full_time)="Πλήρους απασχόλησης εργασία"

heartage$insurance_covered=factor(heartage$insurance_covered,levels = c(1,2),labels = c("Yes","No"))
var_label(heartage$insurance_covered)="βιβλιάριο υγείας σε ισχύ"

heartage$area=factor(heartage$area,levels = 1:11,labels = c("Αθήνα","Κρήτη","Θεσσαλονίκη","Θράκη","Θεσσαλία","Πελοπόννησος","Ήπειρος","Κέρκυρα","Στερεά Ελλάδα","Μακεδονία","Λέσβος-Ρόδος"))
var_label(heartage$area)="Περιοχή"

heartage$birthplace_cat=factor(heartage$birthplace_cat,levels = 1:6,labels = c("Ελλάδα/Κύπρος","Βαλκάνια","Αν.Ευρώπη/πρώην Σ.Ενωση","Δ.ευρωπη/αμερική/Αυστραλία","Αφρική","Ασία"))
var_label(heartage$birthplace_cat)="Χώρα γέννησης"

heartage$origin=factor(heartage$origin,levels = 1:5,labels = c("Greek/WE","Africa","East Europe/ former Soviet Union","Asia","America/Canada"))
#den yparxei label ths metablhths `origin`

heartage$single=factor(heartage$single,levels = c(0,1),labels = c("Έγγαμος/Σε συμβίωση","Μόνος"))
var_label(heartage$single)="Οικογενειακή κατάσταση"

heartage$anergos=factor(heartage$anergos,levels = c(0,1),labels = c("Μη άνεργος","Ανεργος"))
var_label(heartage$anergos)="Ανεργος"

heartage$e_perixeiridas=factor(heartage$e_perixeiridas,levels = 1:3,labels = c("Μικρή (17-22)","Μεσαία (23-32)","Μεγάλη (33-52)"))
var_label(heartage$e_perixeiridas)="Μέγεθος περιχειρίδας"

heartage$smoker=factor(heartage$smoker,levels = 1:3,labels = c("Καπνιστής","Πρώην καπνιστής","Ποτέ καπνιστής"))
var_label(heartage$smoker)="Κάπνισμα"

###### new variable about smoke ######

heartage$tobacco=ifelse(heartage$smoker == "Καπνιστής", 1, 
                        ifelse(is.na(heartage$smoker),NA,0))
heartage$tobacco=factor(heartage$tobacco,levels = c(0,1),labels = c("No smoker","Smoker"))
var_label(heartage$tobacco)="Καπνιστής/τρια"

###############

heartage$eisodima=factor(heartage$eisodima,levels = 1:3,labels = c("Up to 900€","900€-1.700€",">1.700€"))
var_label(heartage$eisodima)="Εισόδημα"

###### settings for self-reported diseases ######

varlist=c("cholesterine","hypertension","myocardial","coronary","bypass",
          "stroke","afib","rheumatoid","lupus","osteoporosis","asthma",
          "allergic_rinitis","tubercolosis","sleep_apnoea","cancer",
          "lemphoma","depression","bronchitis","thyro")

heartage$v888=ifelse(heartage$cholesterine==888 &
                       heartage$hypertension==888 &
                       heartage$myocardial==888 &
                       heartage$coronary==888 &
                       heartage$bypass==888 &
                       heartage$stroke==888 &
                       heartage$afib==888 &
                       heartage$rheumatoid==888 &
                       heartage$lupus==888 &
                       heartage$osteoporosis==888 &
                       heartage$asthma==888 &
                       heartage$allergic_rinitis==888 &
                       heartage$tubercolosis==888 &
                       heartage$sleep_apnoea==888 &
                       heartage$cancer==888 &
                       heartage$lemphoma==888 &
                       heartage$depression==888 &    heartage$bronchitis==888 &    heartage$thyro==888 &
                       heartage$reported_diabetes==888 &
                       heartage$copd==888 &
                       heartage$other==888,1,0)

heartage[heartage$v888==1,varlist]=NA

#heartage$cholesterine=ifelse(heartage$cholesterine==999,NA,
#                             ifelse(heartage$cholesterine==888 | heartage$cholesterine==900,0,heartage$cholesterine))

heartage[varlist]=lapply(heartage[varlist], function(x) {ifelse(x == 999, NA, ifelse(x==888 | x==900,0,x))})


###---------------------------------------------###

heartage$cholesterine=factor(heartage$cholesterine,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$cholesterine)="Χοληστερίνη"

heartage$hypertension=factor(heartage$hypertension,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$hypertension)="Υπέρταση"

heartage$myocardial=factor(heartage$myocardial,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$myocardial)="Έμφραγμα μυοκαρδίου"

heartage$coronary=factor(heartage$coronary,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$coronary)="Στεφανιαία νόσος"

heartage$bypass=factor(heartage$bypass,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$bypass)="Αορτοστεφανιαία παράκαμψη"

heartage$stroke=factor(heartage$stroke,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$stroke)="Εγκεφαλικό επεισόδιο"

heartage$afib=factor(heartage$afib,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$afib)="Κολπική Μαρμαρυγή"

heartage$rheumatoid=factor(heartage$rheumatoid,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$rheumatoid)="Ρευματοειδής Αρθρίτιδα"

heartage$lupus=factor(heartage$lupus,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$lupus)="Συστηματικός Ερυθηματώδης Λύκος"
  
heartage$osteoporosis=factor(heartage$osteoporosis,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$osteoporosis)="Οστεοπόρωση"

heartage$asthma=factor(heartage$asthma,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$asthma)="Άσθμα (Βρογχικό Άσθμα)"

heartage$copd=factor(heartage$copd,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$copd)="Χρόνια Αποφρακτική Πνευμονοπάθεια"

heartage$allergic_rinitis=factor(heartage$allergic_rinitis,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$allergic_rinitis)="Αλλεργική Ρινίτιδα"

heartage$tubercolosis=factor(heartage$tubercolosis,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$tubercolosis)="Φυματίωση"

heartage$sleep_apnoea=factor(heartage$sleep_apnoea,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$sleep_apnoea)="Σύνδρομο άπνοιας στον Ύπνο, Διαταραχή στον ύπνο"

heartage$cancer=factor(heartage$cancer,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$cancer)="Καρκίνο (κακοήθης όγκος, λευχαιμία)"

heartage$lemphoma=factor(heartage$lemphoma,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$lemphoma)="Λέμφωμα"

heartage$depression=factor(heartage$depression,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$depression)="Χρόνια κατάθλιψη"

heartage$other=factor(heartage$other,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$other)="Άλλη πάθηση"

heartage$bronchitis=factor(heartage$bronchitis,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$bronchitis)="Βρογχιτιδα"

heartage$thyro=factor(heartage$thyro,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$thyro)="Θυροειδοπάθεια"

heartage$health_opinion=factor(heartage$health_opinion,levels = 1:5,labels = c("Πολύ καλή","Καλή","Μέτρια","Κακή","Πολύ κακή"))
var_label(heartage$health_opinion)="Αυτοαξιολόγηση κατάστασης υγείας"

heartage$chronic=factor(heartage$chronic,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$chronic)="Χρόνιο πρόβλημα υγείας"

heartage$ind_diab=factor(heartage$ind_diab,levels = c(0,1),labels = c("No","Yes"))
#auth h metavlhth den exei epejhghsh gia tis times 0 & 1, thewrhsa oti einai oxi & nai antistoixa
var_label(heartage$ind_diab)="Θεραπεία για διαβήτη"

heartage$farmako_diab=factor(heartage$farmako_diab,levels = c(0,1),labels = c("No","Yes"))
#auth h metavlhth den exei epejhghsh gia tis times 0 & 1, thewrhsa oti einai oxi & nai antistoixa
var_label(heartage$farmako_diab)="Λήψη φαρμάκου για διαβήτη"
#den yparxei label ths metablhths `farmako_diab`,orisa egw

heartage$insoulini=factor(heartage$insoulini,levels = c(0,1),labels = c("No","Yes"))
#auth h metavlhth den exei epejhghsh gia tis times 0 & 1, thewrhsa oti einai oxi & nai antistoixa
var_label(heartage$insoulini)="Λήψη ινσουλίνης"
#den yparxei label ths metablhths `insoulini`,orisa egw

heartage$reported_diabetes=factor(heartage$reported_diabetes,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$reported_diabetes)="Αναφερόμενος διαβήτης"

heartage$digouanidia=factor(heartage$digouanidia,levels = c(0,1),labels = c("No","Yes"))

heartage$soulfonamidia=factor(heartage$soulfonamidia,levels = c(0,1),labels = c("No","Yes"))

heartage$sunduasmoi=factor(heartage$sunduasmoi,levels = c(0,1),labels = c("No","Yes"))

heartage$aglukosidasi=factor(heartage$aglukosidasi,levels = c(0,1),labels = c("No","Yes"))

heartage$theiazolidinediones=factor(heartage$theiazolidinediones,levels = c(0,1),labels = c("No","Yes"))

heartage$DPP4=factor(heartage$DPP4,levels = c(0,1),labels = c("No","Yes"))

heartage$alla_farmaka=factor(heartage$alla_farmaka,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$alla_farmaka)="Άλλα φάρμακα"

heartage$GLP1=factor(heartage$GLP1,levels = c(0,1),labels = c("No","Yes"))

heartage$SGLT2=factor(heartage$SGLT2,levels = c(0,1),labels = c("No","Yes"))

heartage$insulin_fast=factor(heartage$insulin_fast,levels = c(0,1),labels = c("No","Yes"))

heartage$insulin_mixed=factor(heartage$insulin_mixed,levels = c(0,1),labels = c("No","Yes"))

heartage$insulin_long=factor(heartage$insulin_long,levels = c(0,1),labels = c("No","Yes"))

heartage$trt_htn=factor(heartage$trt_htn,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$trt_htn)="Θεραπεία για υπέρταση"

heartage$statin=factor(heartage$statin,levels = c(0,1),labels = c("No","Yes"))

heartage$ezetimibe=factor(heartage$ezetimibe,levels = c(0,1),labels = c("No","Yes"))

heartage$fibrates=factor(heartage$fibrates,levels = c(0,1),labels = c("No","Yes"))

heartage$omega3=factor(heartage$omega3,levels = c(0,1),labels = c("No","Yes"))

heartage$ind_col=factor(heartage$ind_col,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$ind_col)="Θεραπεία για χοληστερίνη"


###### NEW VARIABLES ABOUT STRESS & DEPRESSION ######

heartage$anxious2=ifelse(heartage$anxious<800,heartage$anxious - 1,NA)
heartage$anxiety_control2=ifelse(heartage$anxiety_control<800,heartage$anxiety_control - 1,NA)
heartage$activity_interest2=ifelse(heartage$activity_interest<800,heartage$activity_interest - 1,NA)
heartage$depression12=ifelse(heartage$depression1<800,heartage$depression1 - 1,NA)


heartage$stress_score=heartage$anxious2+heartage$anxiety_control2
heartage$stress=ifelse(is.na(heartage$stress_score),NA,
                       ifelse(heartage$stress_score>=3,1,0))
heartage$stress=factor(heartage$stress,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$stress)="Άγχος"

heartage$dep_score=heartage$activity_interest2+heartage$depression12
heartage$depressed=ifelse(is.na(heartage$dep_score),NA,
                          ifelse(heartage$dep_score>=3,1,0))
heartage$depressed=factor(heartage$depressed,levels = c(0,1),labels = c("No","Yes"))
var_label(heartage$depressed)="Καταθλιπτκός"





















#### Tables #### 

library(summarytools)
#view(dfSummary(heartage,plain.ascii  = FALSE,style = "grid",graph.magnif = 0.75,valid.col = FALSE,tmp.img.dir  = "/tmp"))

library(gtsummary)
#table1=tbl_summary(heartage)
#modify_caption(table1,caption = "**TABLE 2: Baseline Characteristics**")



#### Sygkrish tou table.3 apo to protocolo ths EMENO me tis parakatw entoles ####


matrixStats::weightedMedian(heartage$age,w=heartage$weight_fin)
DescTools::Quantile(heartage$age,weights = heartage$weight_fin)

Hmisc::wtd.table(heartage$gender,weights = heartage$weight_fin)
4333608/(4333608+4592826)
4592826/(4333608+4592826)

Hmisc::wtd.table(heartage$eisodima,weights = heartage$weight_fin,na.rm = FALSE)
sum(heartage[is.na(heartage$eisodima),]$weight_fin)
3542004.5/(3542004.5+2503938.6+972769.2+1907722)
2503938.6/(3542004.5+2503938.6+972769.2+1907722)
972769.2/(3542004.5+2503938.6+972769.2+1907722)
1907722/(3542004.5+2503938.6+972769.2+1907722)

Hmisc::wtd.table(heartage$education,weights = heartage$weight_fin)
(614324.57+1960203.22)/(614324.57+1960203.22+1027808.22+2420739.14+720423.82+570428.32+1182486.16+218255.36+91885.58+119879.62)
(1027808.22+2420739.14+720423.82)/(614324.57+1960203.22+1027808.22+2420739.14+720423.82+570428.32+1182486.16+218255.36+91885.58+119879.62)
(570428.32+1182486.16+218255.36+91885.58)/(614324.57+1960203.22+1027808.22+2420739.14+720423.82+570428.32+1182486.16+218255.36+91885.58+119879.62)
(119879.62)/(614324.57+1960203.22+1027808.22+2420739.14+720423.82+570428.32+1182486.16+218255.36+91885.58+119879.62)

Hmisc::wtd.table(heartage$single,weights = heartage$weight_fin)
5444439.92/(5444439.92+3388776.82+93217.27)
3388776.82/(5444439.92+3388776.82+93217.27)
93217.27/(5444439.92+3388776.82+93217.27)

Hmisc::wtd.table(heartage$job_status,weights = heartage$weight_fin)
(3453140.59)/(3453140.59+1364812.15+633786.01+2212947.49+949145.65+121114.74+13676.46+69111.64+108699.27)
(1364812.15)/(3453140.59+1364812.15+633786.01+2212947.49+949145.65+121114.74+13676.46+69111.64+108699.27)
(2212947.49+949145.65)/(3453140.59+1364812.15+633786.01+2212947.49+949145.65+121114.74+13676.46+69111.64+108699.27)
(633786.01+121114.74+13676.46+69111.64+108699.27)/(3453140.59+1364812.15+633786.01+2212947.49+949145.65+121114.74+13676.46+69111.64+108699.27)

Hmisc::wtd.table(heartage$birthplace_cat,weights = heartage$weight_fin)
(7799047.32)/(7799047.32+529438.59+147775.77+152302.48+77941.43+94252.14+125676.28)
(529438.59)/(7799047.32+529438.59+147775.77+152302.48+77941.43+94252.14+125676.28)
(147775.77)/(7799047.32+529438.59+147775.77+152302.48+77941.43+94252.14+125676.28)
(152302.48)/(7799047.32+529438.59+147775.77+152302.48+77941.43+94252.14+125676.28)
(77941.43)/(7799047.32+529438.59+147775.77+152302.48+77941.43+94252.14+125676.28)
(94252.14)/(7799047.32+529438.59+147775.77+152302.48+77941.43+94252.14+125676.28)
(125676.28)/(7799047.32+529438.59+147775.77+152302.48+77941.43+94252.14+125676.28)

#bghkan idia noumera(weighted) me ton table.3



