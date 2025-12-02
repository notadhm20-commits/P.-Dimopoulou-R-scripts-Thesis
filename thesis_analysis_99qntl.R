#----------------------------------------------#
#------remove 99o quantile from deviation------#
#----------------------------------------------#

vars=c("diff_age", "age", "gender", "tobacco", "final_diab", "studies", "area2", "waist.height_cat", "active", "multimorbidity", "depressed")

table(heartage$age_gr)
quantile(heartage[heartage$age_gr=="18-29",]$diff_age,probs = c(0,0.25,0.5,0.75,0.99),na.rm = T)
quantile(heartage[heartage$age_gr=="30-39",]$diff_age,probs = c(0,0.25,0.5,0.75,0.99),na.rm = T)
quantile(heartage[heartage$age_gr=="40-49",]$diff_age,probs = c(0,0.25,0.5,0.75,0.99),na.rm = T)
quantile(heartage[heartage$age_gr=="50-59",]$diff_age,probs = c(0,0.25,0.5,0.75,0.99),na.rm = T)
quantile(heartage[heartage$age_gr=="60-69",]$diff_age,probs = c(0,0.25,0.5,0.75,0.99),na.rm = T)
quantile(heartage[heartage$age_gr=="70+",]$diff_age,probs = c(0,0.25,0.5,0.75,0.99),na.rm = T)

sum(heartage[heartage$age_gr=="18-29",]$diff_age > quantile(heartage[heartage$age_gr=="18-29",]$diff_age,probs = 0.99,na.rm = T),na.rm = T) #4 atoma sto 99o quantile
sum(heartage[heartage$age_gr=="30-39",]$diff_age > quantile(heartage[heartage$age_gr=="30-39",]$diff_age,probs = 0.99,na.rm = T),na.rm = T) #6 atoma
sum(heartage[heartage$age_gr=="40-49",]$diff_age > quantile(heartage[heartage$age_gr=="40-49",]$diff_age,probs = 0.99,na.rm = T),na.rm=T) #8 atoma
sum(heartage[heartage$age_gr=="50-59",]$diff_age > quantile(heartage[heartage$age_gr=="50-59",]$diff_age,probs = 0.99,na.rm = T),na.rm = T) #9 atoma
sum(heartage[heartage$age_gr=="60-69",]$diff_age > quantile(heartage[heartage$age_gr=="60-69",]$diff_age,probs = 0.99,na.rm = T),na.rm = T) #8 atoma
sum(heartage[heartage$age_gr=="70+",]$diff_age > quantile(heartage[heartage$age_gr=="70+",]$diff_age,probs = 0.99,na.rm = T),na.rm = T) #8 atoma

heartage18=heartage[heartage$age_gr=="18-29",c("age_gr",vars,"weight_fin","blockid","strata","emenoid")]
heartage30=heartage[heartage$age_gr=="30-39",c("age_gr",vars,"weight_fin","blockid","strata","emenoid")]
heartage40=heartage[heartage$age_gr=="40-49",c("age_gr",vars,"weight_fin","blockid","strata","emenoid")]
heartage50=heartage[heartage$age_gr=="50-59",c("age_gr",vars,"weight_fin","blockid","strata","emenoid")]
heartage60=heartage[heartage$age_gr=="60-69",c("age_gr",vars,"weight_fin","blockid","strata","emenoid")]
heartage70=heartage[heartage$age_gr=="70+",c("age_gr",vars,"weight_fin","blockid","strata","emenoid")]

heartage18=heartage18[heartage18$diff_age <= quantile(heartage18$diff_age,probs = 0.99,na.rm = T) | is.na(heartage18$diff_age),]
heartage30=heartage30[heartage30$diff_age <= quantile(heartage30$diff_age,probs = 0.99,na.rm = T) | is.na(heartage30$diff_age),]
heartage40=heartage40[heartage40$diff_age <= quantile(heartage40$diff_age,probs = 0.99,na.rm = T) | is.na(heartage40$diff_age),]
heartage50=heartage50[heartage50$diff_age <= quantile(heartage50$diff_age,probs = 0.99,na.rm = T) | is.na(heartage50$diff_age),]
heartage60=heartage60[heartage60$diff_age <= quantile(heartage60$diff_age,probs = 0.99,na.rm = T) | is.na(heartage60$diff_age),]
heartage70=heartage70[heartage70$diff_age <= quantile(heartage70$diff_age,probs = 0.99,na.rm = T) | is.na(heartage70$diff_age),]

heartage_99qntl=rbind(heartage18,heartage30,heartage40,heartage50,heartage60,heartage70)

hist(heartage$diff_age,breaks = 30)
hist(heartage_99qntl$diff_age,breaks = 30)

summary(heartage$diff_age)
summary(heartage_99qntl$diff_age)

design_99qntl=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage_99qntl,nest = T)
model_99qntl=svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed
                    +gender*ns(age,df=4)
                    +gender*multimorbidity
                    +gender*studies,design = design_99qntl,family = "gaussian")
summary(model_99qntl)
model_99qntl$aic

#vs.
summary(final_model)


tbl_regression(model_99qntl,intercept = T,estimate_fun = label_style_sigfig(digits = 4),pvalue_fun = label_style_pvalue(digits = 2)) |>
  modify_header(label="**Variables**",estimate="**Coefficient**",p.value="**Pr(>|t|)**") |>
  bold_p() |>
  bold_labels() |>
  modify_column_unhide(column = std.error) |>
  modify_caption("**Table 14.** Weighted linear regression model without deviation's 99th quantile.") |>
  as_gt()|>
  gt::gtsave(filename = "table_wglm_model_99qntl.docx")
