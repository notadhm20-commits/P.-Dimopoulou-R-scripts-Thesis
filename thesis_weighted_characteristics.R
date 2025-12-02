### new variables about demographic characteristics ###

#heartage$studies=ifelse(is.na(heartage$education),NA,
#                        ifelse(heartage$education=="dhmotiko",1,
#                              ifelse(heartage$education=="gymnasio" | heartage$education=="lykeio or TEE" | heartage$education=="IEK",2,
#                                      ifelse(heartage$education=="TEI" | heartage$education=="Bachelor" | heartage$education=="Master" |heartage$education=="PhD",3,0))))
#heartage$studies=factor(heartage$studies,levels = 0:3,labels = c("not primary","primary","secondary or postsecondary","university or higher"))

heartage$studies=ifelse(is.na(heartage$education),NA,
                        ifelse(heartage$education=="oxi dhmmotiko" | heartage$education=="dhmotiko",0,
                               ifelse(heartage$education=="gymnasio" | heartage$education=="lykeio or TEE" | heartage$education=="IEK",1,2)))
heartage$studies=factor(heartage$studies,levels = 0:2,labels = c("up to primary","secondary or postsecondary","university or higher"))
var_label(heartage$studies)="Education level"

heartage$employed=ifelse(is.na(heartage$job_status),NA,
                         ifelse(heartage$job_status=="Απασχολούμενος/η",1,
                                ifelse(heartage$job_status=="Συνταξιούχος" | heartage$job_status=="Οικιακά",2,
                                       ifelse(heartage$job_status=="Σπουδαστής" | heartage$job_status=="Μη εργαζόμενος (Αναπηρία)" | heartage$job_status=="Στρ. Θητεία" | heartage$job_status=="Άλλο",3,0))))
heartage$employed=factor(heartage$employed,levels = 0:3,labels = c("Unemployed","Employed","Retired or household","Other"))
var_label(heartage$employed)="Employment status"

heartage$age_categ=ifelse(heartage$age>=30,1,0)
heartage$age_categ=factor(heartage$age_categ,levels = c(0,1),labels = c("18-29",">30"))
var_label(heartage$age_categ)="Age categories"


##### table after post stratification weighting #####

#settings

heartage$gender=factor(heartage$gender,levels = c(0,1),labels = c("male","female"))
var_label(heartage$gender)="Gender"

levels(heartage$single)=c("Married or in cohabitation","Single")

levels(heartage$birthplace_cat)=c("Greece or Cyprus","Balkans","East Europe or Former Soviet Union","West Europe or Australia or America","Africa","Asia")

heartage$FRS=100*round(heartage$FRS,4)

library("survey")

options("survey.lonely.psu"="adjust")
design=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage,nest = T)

svymean(~age,design = design)
svyvar(~age,design = design)
sqrt(svyvar(~age,design = design))
svyquantile(~age,design = design,quantiles = c(0.25,0.5,0.75),na.rm=T,ci=F,se=F)
svyquantile(~heart_age,design = design,quantiles = c(0.25,0.5,0.75),na.rm=T,ci=F,se=F)

## table for demographic characteristics (weighted)
library(gtsummary)

table_general=tbl_svysummary(design,
                     include = c(age,gender,studies,eisodima,single,employed,birthplace_cat),
                     label = list(age="Age (years)",eisodima="Household Income",single="Family status",birthplace_cat="Country of birth"),
                     statistic = list(all_continuous() ~ "{median} ({p25}, {p75})", 
                                      all_categorical() ~ "{n_unweighted} ({p}%)"),
                     missing_stat = "{N_miss_unweighted}",
                     digits = list(age~c(0,1,1), all_categorical()~c(0,1)),
                     type = all_continuous()~"continuous2")


setwd("C:/Users/notad/OneDrive/Έγγραφα/Διπλωματική")


table_general |> 
  add_stat_label(label=list(all_continuous()~"weighted median(IQR)",all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "**Demographic characteristics**", stat_0 = "**Statistics**") |>
  modify_caption("**Table 1.** Demographic characteristics after poststratification weighting (N=4272).") |>
  as_gt()|>
  gt::gtsave(filename = "table_demographic_characteristics.docx")


## table for FRS (weighted)

tableFRS=tbl_svysummary(design,
                        by=age_categ,
                        include = FRS,
                        label = list(FRS="Framingham risk score"),
                        statistic = list(all_continuous() ~ "{median}% ({p25}%, {p75}%)", 
                                         all_categorical() ~ "{n_unweighted} ({p}%)"),
                        missing_stat = "{N_miss_unweighted}",
                        digits = ~1,
                        type = all_continuous()~"continuous2")
tableFRS |> 
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~"weighted median(IQR)",all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_1="**18-29**  \nN=410",stat_2="**>30**  \nN=3862") |>
  modify_caption("**Table 2.** Framingham risk score for age up to 30 and >30 after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_FRS.docx")


tableFRS.by.age=tbl_svysummary(design,
                               by=age_gr,
                               include = FRS,
                               label = list(FRS="Framingham risk score"),
                               statistic = list(all_continuous() ~ "{median}% ({p25}%, {p75}%)", 
                                                all_categorical() ~ "{n_unweighted} ({p}%)"),
                               missing_stat = "{N_miss_unweighted}",
                               digits = ~1,
                               type = all_continuous()~"continuous2")
tableFRS.by.age |> 
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~"weighted median(IQR)",all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_1="**18-29**  \nN=410",stat_2="**30-39**  \nN=584",stat_3="**40-49**  \nN=783",stat_4="**50-59**  \nN=860",stat_5="**60-69**  \nN=840",stat_6="**70+**  \nN=795") |> 
  modify_caption("Framingham risk score by age after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_FRS_by_age.docx")


tableFRS2=tbl_svysummary(design,
                        include = FRS,
                        label = list(FRS="Framingham risk score"),
                        statistic = list(all_continuous() ~ c("{mean}% ({sd}%)", "{median}% ({p25}%, {p75}%)", "{min}%, {max}%"), 
                                         all_categorical() ~ "{n_unweighted} ({p}%)"),
                        missing_stat = "{N_miss_unweighted}",
                        digits = ~1,
                        type = all_continuous()~"continuous2")
tableFRS2 |> 
  add_stat_label(label=list(all_continuous()~c("weighted mean(SD)","weighted median(IQR)","min, max"),all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_0="**N = 4272**") |>
  modify_caption("Framingham's characteristics after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_FRS2.docx")


tableFRS_final=tbl_svysummary(design,
                              by=age_gr,
                              include = FRS,
                              label = list(FRS="Framingham risk score"),
                              statistic = list(all_continuous() ~ c("{mean}% ({sd}%)", "{median}% ({p25}%, {p75}%)", "{min}%, {max}%"), 
                                               all_categorical() ~ "{n_unweighted} ({p}%)"),
                              missing_stat = "{N_miss_unweighted}",
                              digits = ~1,
                              type = all_continuous()~"continuous2")
tableFRS_final |>
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~c("weighted mean(SD)","weighted median(IQR)","min, max"),all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_1="**18-29** \nN=410",stat_2="**30-39** \nN=584",stat_3="**40-49** \nN=783",stat_4="**50-59** \nN=860",stat_5="**60-69** \nN=840",stat_6="**70+** \nN=795") |> 
  modify_caption("**Table 2.** Framingham risk score by age after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_FRS_final.docx")


## table for heart age (weighted)

table_heart_age=tbl_svysummary(design,
                        by=age_categ,
                        include = heart_age,
                        label = list(heart_age="Heart age"),
                        missing_stat = "{N_miss_unweighted}",
                        digits = ~1,
                        type = all_continuous()~"continuous2")
table_heart_age |> 
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~"weighted median(IQR)",all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_1="**18-29**  \nN=410",stat_2="**>30**  \nN=3862") |>
  modify_caption("**Table 3.** Heart age characteristics for age up to 30 and >30 after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_heart_age.docx")


table_heart_age2=tbl_svysummary(design,
                               by=age_gr,
                               include = heart_age,
                               label = list(heart_age="Heart age"),
                               statistic = list(all_continuous() ~ c("{mean} ({sd})", "{median} ({p25}, {p75})", "{min}, {max}"), 
                                                all_categorical() ~ "{n_unweighted} ({p}%)"),
                               missing_stat = "{N_miss_unweighted}",
                               digits = ~1,
                               type = all_continuous()~"continuous2")
table_heart_age2 |> 
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~c("weighted mean(SD)","weighted median(IQR)","min, max"),all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_1="**18-29**  \nN=410",stat_2="**30-39**  \nN=584",stat_3="**40-49**  \nN=783",stat_4="**50-59**  \nN=860",stat_5="**60-69**  \nN=840",stat_6="**70+**  \nN=795") |> 
  modify_caption("**Table 3.** Heart age characteristics by age after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_heart_age2.docx")


table_heart_age3=tbl_svysummary(design,
                                by=age_gr,
                                include = c(heart_age,age),
                                label = list(heart_age="Heart age",age="Real age"),
                                statistic = list(all_continuous() ~ c("{mean} ({sd})", "{median} ({p25}, {p75})", "{min}, {max}"), 
                                                 all_categorical() ~ "{n_unweighted} ({p}%)"),
                                missing_stat = "{N_miss_unweighted}",
                                digits = ~1,
                                type = all_continuous()~"continuous2")
table_heart_age3 |> 
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~c("weighted mean(SD)","weighted median(IQR)","min, max"),all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_1="**18-29**  \nN=410",stat_2="**30-39**  \nN=584",stat_3="**40-49**  \nN=783",stat_4="**50-59**  \nN=860",stat_5="**60-69**  \nN=840",stat_6="**70+**  \nN=795") |> 
  modify_caption("**Table 4.** Heart age and real age characteristics by age after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_heart_age3.docx")


table_heart_age_by_gender=tbl_svysummary(design,
                                by=gender,
                                include = c(heart_age,age),
                                label = list(heart_age="Heart age",age="Real age"),
                                statistic = list(all_continuous() ~ c("{mean} ({sd})", "{median} ({p25}, {p75})", "{min}, {max}"), 
                                                 all_categorical() ~ "{n_unweighted} ({p}%)"),
                                missing_stat = "{N_miss_unweighted}",
                                digits = ~1,
                                type = all_continuous()~"continuous2")
table_heart_age_by_gender |> 
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~c("weighted mean(SD)","weighted median(IQR)","min, max"),all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_1="**Male**  \nN=1817",stat_2="**Female**  \nN=2455") |> 
  modify_caption("**Table 4.** Heart age and real age characteristics by gender after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_heart_age_by_gender.docx")


## table for deviation between heart age and real age (weighted)

table_deviation_by_age=tbl_svysummary(design,
                                      by=age_gr,
                                      include = diff_age,
                                      label = list(diff_age="Deviation between heart age and real age"),
                                      statistic = list(all_continuous() ~ c("{mean} ({sd})", "{median} ({p25}, {p75})", "{min}, {max}"), 
                                                       all_categorical() ~ "{n_unweighted} ({p}%)"),
                                      missing_stat = "{N_miss_unweighted}",
                                      digits = ~1,
                                      type = all_continuous()~"continuous2")
table_deviation_by_age |>
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~c("weighted mean(SD)","weighted median(IQR)","min, max"),all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label="",stat_1="**18-29** \nN=410",stat_2="**30-39** \nN=584",stat_3="**40-49** \nN=783",stat_4="**50-59** \nN=860",stat_5="**60-69** \nN=840",stat_6="**70+** \nN=795") |>
  modify_caption("**Table 5.** Deviation between heart age and real age by age category after poststratification weighting") |>
  as_gt()|>
  gt::gtsave(filename = "table_deviation_by_age.docx")

table_deviation_by_gender=tbl_svysummary(design,
                                         by=gender,
                                         include = c(diff_age,heart_age,age),
                                         label = list(diff_age="Deviation=heart age - real age",heart_age="Heart age",age="Real age"),
                                         statistic = list(all_continuous() ~ c("{mean} ({sd})", "{median} ({p25}, {p75})", "{min}, {max}"), 
                                                          all_categorical() ~ "{n_unweighted} ({p}%)"),
                                         missing_stat = "{N_miss_unweighted}",
                                         digits = ~1,
                                         type = all_continuous()~"continuous2")
table_deviation_by_gender |> 
  add_overall(col_label = "**Overall**  \nN = 4272") |>
  add_stat_label(label=list(all_continuous()~c("weighted mean(SD)","weighted median(IQR)","min, max"),all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "",stat_1="**Male**  \nN=1817",stat_2="**Female**  \nN=2455") |> 
  modify_caption("**Table** Deviation,heart age and real age characteristics by gender after poststratification weighting.") |>
  as_gt()|>
  gt::gtsave(filename = "table_deviation_by_gender.docx")


##table for the variables included in FRS (unweighted!!!)

#FRS>80%
library(arsenal)
control = tableby.control(test=FALSE, total=TRUE,numeric.stats=c("median", "q1q3","min","max"), stats.labels=list(median='Median', q1q3='Q1,Q3',min='min',max='max'),digits = 1)
table_FRS.variables=tableby(~age+chol+hdl+e_pieseis_average_a,data = heartage[heartage$FRS>80 & !is.na(heartage$FRS),],control = control)
summary(table_FRS.variables,text=T,labelTranslations=list(age="Age(years)",chol="Total cholesterol",hdl="HDL cholisterol",e_pieseis_average_a="Systolic blood pressure"))

table_FRS80.variables = heartage[heartage$FRS>80 & !is.na(heartage$FRS),] |>
  select(age, chol, hdl, e_pieseis_average_a,HbA1c,glycose) |>
  tbl_summary(label = list(age="Age(years)",chol="Total cholesterol",hdl="HDL cholisterol",e_pieseis_average_a="Systolic blood pressure",HbA1c="HbA1c",glycose="Fasting Glucose"),statistic = all_continuous()~c("{median} ({p25}, {p75})","{min} , {max}"),digits = ~1,type = all_continuous()~"continuous2") |>
  bold_labels() |>
  modify_caption("Τhe characteristics of the following variables refer to the case where the Framingham risk score is greater than 80%") 

#FRS>60%
table_FRS60.variables = heartage[heartage$FRS>60 & !is.na(heartage$FRS),] |>
  select(age, chol, hdl, e_pieseis_average_a,HbA1c,glycose) |>
  tbl_summary(label = list(age="Age(years)",chol="Total cholesterol",hdl="HDL cholisterol",e_pieseis_average_a="Systolic blood pressure",HbA1c="HbA1c",glycose="Fasting Glucose"),statistic = all_continuous()~c("{median} ({p25}, {p75})","{min} , {max}"),digits = ~1,type = all_continuous()~"continuous2") |>
  bold_labels() |>
  modify_caption("Τhe characteristics of the following variables refer to the case where the Framingham risk score is greater than 60%")


#FRS total
table_FRStotal.variables = heartage |>
  select(age, chol, hdl, e_pieseis_average_a,HbA1c,glycose) |>
  tbl_summary(label = list(age="Age(years)",chol="Total cholesterol",hdl="HDL cholesterol",e_pieseis_average_a="Systolic blood pressure",HbA1c="HbA1c",glycose="Fasting Glucose"),
              statistic = all_continuous()~c("{median} ({p25}, {p75})","{min} , {max}"),
              digits = ~1,
              type = all_continuous()~"continuous2") |>
  bold_labels() |>
  modify_caption("Characteristics of the variables that calculate the Framingham risk score") 


tbl_merge(tbls=list(table_FRStotal.variables,table_FRS60.variables,table_FRS80.variables),tab_spanner = c("**Overall FRS**","**FRS>60%**","**FRS>80%**")) |>
  as_gt()|>
  gt::gtsave(filename = "table_FRS.variables.docx")


#list for FRS>90%
sum(heartage$FRS>90,na.rm = T)

library(kableExtra)
library(dplyr)

heartage[heartage$FRS>90 & !is.na(heartage$FRS),c("emenoid","age","gender","hdl","chol","e_pieseis_average_a","glycose","FRS","final_diab","tobacco")] |>
  arrange(FRS) |>
  kable(caption = "Characteristics of the variables that calculate the Framingham risk score when FRS>90%",col.names = c("ID","Age (years)","Gender","HDL cholesterol","Total cholesterol","Systolic blood pressure","Fasting Glucose","FRS","Diabetic","Smoker")) |> 
  kable_styling(full_width = F) |>
  save_kable(file = "FRS90.html")



#dataset με ακραίες τιμές στις μεταβλητές που χρησιμοποιούνται για τον υπολογισμό του FRS
#χοληστερίνη ολική>350, πίεση>200, γλυκόζη νηστείας >300 και  HDL<20
# & UNWEIGHTED table

highrisk_data=data.frame(heartage[which(heartage$chol>350 | heartage$hdl<20 | heartage$glycose>300 | heartage$e_pieseis_average_a>200),c("gender","age","hdl","chol","e_pieseis_average_a","glycose")])

highrisk_data[highrisk_data$hdl<20 & highrisk_data$e_pieseis_average_a>200,] |> 
  kable(col.names = c("Gender","Age (years)","HDL cholesterol","Total cholesterol","Systolic blood pressure","Fasting Glucose")) |> 
  kable_styling() |>
  save_kable(file = "high_risk_table.html")

table_hdl20 = heartage[which(heartage$hdl<20),] |>
  select(age, gender, chol, e_pieseis_average_a, glycose) |>
  tbl_summary(label = list(age="Age(years)",gender="Gender",chol="Total cholesterol",e_pieseis_average_a="Systolic blood pressure",glycose="Fasting Glucose"),statistic = all_continuous()~c("{median} ({p25}, {p75})","{min} , {max}"),digits = list(all_continuous()~c(1,1,1), all_categorical()~c(0,1)),type = all_continuous()~"continuous2") |>
  add_stat_label(label=all_categorical()~"n(%)") |>
  bold_labels() |>
  modify_caption("Τhe characteristics of the following variables refer to the case where the HDL cholesterol is less than 20mg/dL") 

table_chol350 = heartage[which(heartage$chol>350),] |>
  select(age, gender, hdl, e_pieseis_average_a, glycose) |>
  tbl_summary(label = list(age="Age(years)",gender="Gender",hdl="HDL cholesterol",e_pieseis_average_a="Systolic blood pressure",glycose="Fasting Glucose"),statistic = all_continuous()~c("{median} ({p25}, {p75})","{min} , {max}"),digits = list(all_continuous()~c(1,1,1), all_categorical()~c(0,1)),type = all_continuous()~"continuous2") |>
  add_stat_label(label=all_categorical()~"n(%)") |>
  bold_labels() |>
  modify_caption("Τhe characteristics of the following variables refer to the case where the Total Cholesterol is more than 350mg/dL") 

table_piesh200 = heartage[which(heartage$e_pieseis_average_a>200),] |>
  select(age, gender, hdl, chol, glycose) |>
  tbl_summary(label = list(age="Age(years)",gender="Gender",hdl="HDL cholesterol",chol="Total cholesterol",glycose="Fasting Glucose"),statistic = all_continuous()~c("{median} ({p25}, {p75})","{min} , {max}"),digits = list(all_continuous()~c(1,1,1), all_categorical()~c(0,1)),type = all_continuous()~"continuous2") |>
  add_stat_label(label=all_categorical()~"n(%)") |>
  bold_labels() |>
  modify_caption("Τhe characteristics of the following variables refer to the case where the Systolic blood pressure is more than 200mmHg") 

table_glucose300 = heartage[which(heartage$glycose>300),] |>
  select(age, gender, hdl, chol, e_pieseis_average_a) |>
  tbl_summary(label = list(age="Age(years)",gender="Gender",hdl="HDL cholesterol",chol="Total cholesterol",e_pieseis_average_a="Systolic blood pressure"),statistic = all_continuous()~c("{median} ({p25}, {p75})","{min} , {max}"),digits = list(all_continuous()~c(1,1,1), all_categorical()~c(0,1)),type = all_continuous()~"continuous2") |>
  add_stat_label(label=all_categorical()~"n(%)") |>
  bold_labels() |>
  modify_caption("Τhe characteristics of the following variables refer to the case where the Fasting Glucose is more than 300mg/dL") 

tbl_merge(tbls=list(table_chol350,table_hdl20,table_piesh200,table_glucose300),tab_spanner = c("**chol>350mg/dL**","**HDL<20mg/dL**","**blood pressure>200mmHg**","**glucose>300mg/dL**")) |>
  as_gt()|>
  gt::gtsave(filename = "table_high.risk.variables.docx")


#table for HDL>90

table_hdl90 = heartage[which(heartage$hdl>90),] |>
  select(age, gender, hdl, chol, e_pieseis_average_a,glycose) |>
  tbl_summary(label = list(age="Age(years)",gender="Gender",hdl="HDL cholesterol",chol="Total cholesterol",e_pieseis_average_a="Systolic blood pressure",glycose="Fasting Glucose"),statistic = all_continuous()~c("{median} ({p25}, {p75})","{min} , {max}"),digits = list(all_continuous()~c(1,1,1), all_categorical()~c(0,1)),type = all_continuous()~"continuous2") |>
  add_stat_label(label=all_categorical()~"n(%)") |>
  bold_labels() |>
  modify_caption("Τhe characteristics of the following variables refer to the case where the HDL cholesterol is more than 90mg/dL")  |>
  as_gt()|>
  gt::gtsave(filename = "table_hdl90.docx")

#list for chol>350
sum(heartage$chol>350,na.rm = T)

heartage[heartage$chol>350 & !is.na(heartage$chol),c("emenoid","age","gender","chol","hdl","e_pieseis_average_a","glycose","FRS")] |>
  arrange(chol) |>
  kable(caption = "Characteristics of the variables that calculate the Framingham risk score when Total cholesterol >350mg/dL",col.names = c("ID","Age (years)","Gender","Total cholesterol","HDL cholesterol","Systolic blood pressure","Fasting Glucose","FRS")) |> 
  kable_styling(full_width = F) |>
  save_kable(file = "chol350.list.html")

#list for hdl<20
sum(heartage$hdl<20,na.rm = T)

heartage[heartage$hdl<20 & !is.na(heartage$hdl),c("emenoid","age","gender","hdl","chol","e_pieseis_average_a","glycose","FRS")] |>
  arrange(hdl) |>
  kable(caption = "Characteristics of the variables that calculate the Framingham risk score when HDL cholesterol <20mg/dL",col.names = c("ID","Age (years)","Gender","HDL cholesterol","Total cholesterol","Systolic blood pressure","Fasting Glucose","FRS")) |> 
  kable_styling(full_width = F) |>
  save_kable(file = "hdl20.list.html")

#list for syst. blood pressure>200
sum(heartage$e_pieseis_average_a>200,na.rm = T)

heartage[heartage$e_pieseis_average_a>200 & !is.na(heartage$e_pieseis_average_a),c("emenoid","age","gender","e_pieseis_average_a","hdl","chol","glycose","FRS")] |>
  arrange(e_pieseis_average_a) |>
  kable(caption = "Characteristics of the variables that calculate the Framingham risk score when Systolic blood pressure >200mmHg",col.names = c("ID","Age (years)","Gender","Systolic blood pressure","HDL cholesterol","Total cholesterol","Fasting Glucose","FRS")) |> 
  kable_styling(full_width = F) |>
  save_kable(file = "pressure200.list.html")

#list for glucose>300
sum(heartage$glycose>300,na.rm = T)

heartage[heartage$glycose>300 & !is.na(heartage$glycose),c("emenoid","age","gender","glycose","hdl","chol","e_pieseis_average_a","FRS")] |>
  arrange(glycose) |>
  kable(caption = "Characteristics of the variables that calculate the Framingham risk score when Fasting glucose >300mg/dL",col.names = c("ID","Age (years)","Gender","Fasting Glucose","HDL cholesterol","Total cholesterol","Systolic blood pressure","FRS")) |> 
  kable_styling(full_width = F) |>
  save_kable(file = "glucose300.list.html")

#list for hdl>90
sum(heartage$hdl>90,na.rm = T)

heartage[heartage$hdl>90 & !is.na(heartage$hdl),c("emenoid","age","gender","hdl","chol","e_pieseis_average_a","glycose","FRS")] |>
  arrange(hdl) |>
  kable(caption = "Characteristics of the variables that calculate the Framingham risk score when HDL cholesterol >90mg/dL",col.names = c("ID","Age (years)","Gender","HDL cholesterol","Total cholesterol","Systolic blood pressure","Fasting Glucose","FRS")) |> 
  kable_styling(full_width = F) |>
  save_kable(file = "hdl90.list.html")



## table for deviation by gender & smoke status (weighted)
tbl <- 
      subset(design, !is.na(tobacco)) %>% 
       tbl_strata(
           strata = gender,
           .tbl_fun = 
               ~ .x %>% 
               tbl_svysummary(
                   by = tobacco,
                   include = c(age_gr,age,heart_age,diff_age),
                   label = list(age_gr="Real age category (years)",age="Real age(years)",heart_age="Heart age",diff_age="Deviation=heart age - real age (years)"),
                   statistic = list(all_continuous() ~ "{median} ({p25}, {p75})", 
                                    all_categorical() ~ "{n_unweighted} ({p}%)"),
                   missing_stat = "{N_miss_unweighted}",
                   digits = ~1,
                   type = all_continuous()~"continuous2")
               )
tbl |>
  bold_labels() |>
  modify_header(label="",stat_1_1="**non-smokers** \nN= 1024",stat_2_1="**smokers** \nN=745",stat_1_2="**non-smokers** \nN=1673",stat_2_2="**smokers** \nN=737") |>
  modify_footnote(all_stat_cols()~"n (weighted %) for age category; weighted median (IQR) for real age, heart age and deviation") |>
  as_gt()|>
  gt::gtsave(filename = "table_by_tobacco_gender.docx")

  



tbl_fns=subset(design,!is.na(heartage$tobacco) & heartage$gender=="female" & heartage$tobacco=="No smoker") |> 
  tbl_svysummary(by= age_gr,include = c(age,heart_age,diff_age),
                 label = list(age="Real age (years)",heart_age="Heart age (years)",diff_age="Deviation=heart age - real age (years)"),
                 statistic = list(all_continuous()~"{median} ({p25}, {p75})",
                                  all_categorical()~"{n_unweighted} ({p}%)"),
                 missing_stat = "{N_miss_unweighted}",
                 digits = list(age~c(0,1,1),all_categorical()~c(0,1)),
                 type = all_continuous()~"continuous2")
tbl_fns |>
  add_stat_label(label=list(all_continuous()~"weighted median(IQR)",all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "**Female non-smoker**", stat_1 = "**18-29** \nN=131",stat_2="**30-39** \nN=186",stat_3="**40-49** \nN=268",stat_4="**50-59** \nN=328",stat_5="**60-69** \nN=358",stat_6="**70+** \nN=402") |>
  modify_caption("**Table** Age, heart age and deviation age for female non-smokers after poststratification (N=1673)") |>
  as_gt()|>
  gt::gtsave(filename = ".docx")


tbl_fs=subset(design,!is.na(heartage$tobacco) & heartage$gender=="female" & heartage$tobacco=="Smoker") |> 
  tbl_svysummary(by= age_gr,include = c(age,heart_age,diff_age),
                 label = list(age="Real age (years)",heart_age="Heart age (years)",diff_age="Deviation=heart age - real age (years)"),
                 statistic = list(all_continuous()~"{median} ({p25}, {p75})",
                                  all_categorical()~"{n_unweighted} ({p}%)"),
                 missing_stat = "{N_miss_unweighted}",
                 digits = list(age~c(0,1,1),all_categorical()~c(0,1)),
                 type = all_continuous()~"continuous2")
tbl_fs |>
  add_stat_label(label=list(all_continuous()~"weighted median(IQR)",all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "**Female smokers**", stat_1 = "**18-29** \nN=82",stat_2="**30-39** \nN=139",stat_3="**40-49** \nN=212",stat_4="**50-59** \nN=184",stat_5="**60-69** \nN=91",stat_6="**70+** \nN=29") |>
  modify_caption("**Table** Age, heart age and deviation age for female smokers after poststratification (N=737)") |>
  as_gt()|>
  gt::gtsave(filename = ".docx")












library(arsenal)
summary(tableby(~age+heart_age+gender,data = heartage,weights = weight_fin,control = tableby.control(test=FALSE, total=TRUE,numeric.stats=c("median", "q1q3","Nmiss"),cat.stats=c("countpct","Nmiss"), stats.labels=list(median='Median', q1q3='Q1,Q3',Nmiss="Unknown"),digits = 1)),text=T)


table |> 
  add_stat_label(label=list(all_continuous()~"weighted median(IQR)",all_categorical()~"n(weighted %)")) |>
  bold_labels() |>
  modify_header(label = "**Demographic characteristics**", stat_0 = "**Statistics**") |>
  modify_caption("**Table 1.** Demographic characteristics after poststratification weighting (N=4380).") |>
  as_flex_table()|>
  save_as_docx(path=tf)

show_header_names(tableFRS.by.age)
  
