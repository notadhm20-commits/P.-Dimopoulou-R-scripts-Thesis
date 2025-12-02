#----------------------------------------------#
#---------------Univariate models--------------#
#----------------------------------------------#

#library(survey)
#options("survey.lonely.psu"="adjust")
#design=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage,nest = T)


design=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage,nest = T)


#age
library(describedata)
gladder(heartage$age)

mdl_age=svyglm(diff_age~age,design = design,family = "gaussian")
summary(mdl_age) #p-value<2e-16
mdl_age$aic #protimame to age anti gia to age^2 kai to sqrt(age), giati exei mikrotero AIC

#age^2
mdl_age2=svyglm(diff_age~age+I(age^2),design = design,family = "gaussian") 
summary(mdl_age2) #p-value<2e-16
mdl_age2$aic

anova(mdl_age,mdl_age2) #oriaka statistika shmantiko, epilegoume to deutero modelo

#age group
mdl_agecat=svyglm(diff_age~age_gr,design = design,family = "gaussian")
summary(mdl_agecat)
mdl_agecat$aic

#natural splines for age
library(splines)
mdl_agesp=svyglm(diff_age~ns(age,df=4),design = design,family = "gaussian")
summary(mdl_agesp)
mdl_agesp$aic

anova(mdl_age,mdl_agesp) #statistika shmantiko

#gender
mdl_gender=svyglm(diff_age~gender,design = design,family = "gaussian")
summary(mdl_gender) #p-value=0.169

#tobacco
heartage$tobacco=factor(heartage$tobacco,levels = c(0,1),labels = c("No smoker","smoker"))
mdl_tobacco=svyglm(diff_age~tobacco,design = design,family = "gaussian")
summary(mdl_tobacco)
mdl_tobacco$aic

#final_diab
heartage$final_diab=factor(heartage$final_diab,levels = c(0,1),labels = c("No","Yes"))
mdl_diab=svyglm(diff_age~final_diab,design = design,family = "gaussian")
summary(mdl_diab)
mdl_diab$aic

#studies
mdl_edu=svyglm(diff_age~studies,design = design,family = "gaussian") 
summary(mdl_edu)
mdl_edu$aic

#eisodima
mdl_eisodima=svyglm(diff_age~eisodima,design = design,family = "gaussian") 
summary(mdl_eisodima)
mdl_eisodima$aic

#single
mdl_single=svyglm(diff_age~single,design = design,family = "gaussian")
summary(mdl_single)
mdl_single$aic

#birthplace_cat
mdl_birth=svyglm(diff_age~birthplace_cat,design = design,family = "gaussian")
summary(mdl_birth)
mdl_birth$aic

#urban
mdl_urban=svyglm(diff_age~urban,design = design,family = "gaussian")
summary(mdl_urban)
mdl_urban$aic

#area
mdl_area=svyglm(diff_age~area,design = design,family = "gaussian")
summary(mdl_area)
mdl_area$aic

#area2
heartage$area2=ifelse(is.na(heartage$area),NA,
                      ifelse(heartage$area=="Αθήνα",0,
                             ifelse(heartage$area=="Θεσσαλονίκη" | heartage$area=="Θράκη" | heartage$area=="Μακεδονία" | heartage$area=="Ήπειρος",1,
                                    ifelse(heartage$area=="Θεσσαλία" | heartage$area=="Πελοπόννησος" | heartage$area=="Κέρκυρα" | heartage$area=="Στερεά Ελλάδα",2,3))))
heartage$area2=factor(heartage$area2,levels = 0:3,labels = c("Αττική","Βόρεια Ελλάδα","Κεντρική Ελλάδα","Νησιά Αιγαίου/Κρήτη"))

design=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage,nest = T)

mdl_area2=svyglm(diff_age~area2,design = design,family = "gaussian")
summary(mdl_area2)
mdl_area2$aic

#area3
heartage$area3=ifelse(is.na(heartage$area),NA,
                      ifelse(heartage$area=="Αθήνα",0,
                             ifelse(heartage$area=="Θεσσαλονίκη",1,
                                    ifelse(heartage$area=="Κρήτη",2,3))))
heartage$area3=factor(heartage$area3,levels = 0:3,labels = c("Αθήνα","Θεσσαλονίκη","Κρήτη","Άλλο"))

design=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage,nest = T)

mdl_area3=svyglm(diff_age~area3,design = design,family = "gaussian")
summary(mdl_area3)
mdl_area3$aic

#depressed
heartage$depressed=factor(heartage$depressed,levels = c(0,1),labels = c("No","Yes"))

mdl_depressed=svyglm(diff_age~depressed,design = design,family = "gaussian")
summary(mdl_depressed)
mdl_depressed$aic

#bmi
mdl_bmi=svyglm(diff_age~bmi,design = design,family = "gaussian")
summary(mdl_bmi)
mdl_bmi$aic

mdl_bmi2=svyglm(diff_age~bmi+I(bmi^2),design = design,family = "gaussian") 
summary(mdl_bmi2)
mdl_bmi2$aic

anova(mdl_bmi,mdl_bmi2)

mdl_logbmi=svyglm(diff_age~bmi+log(bmi),design = design,family = "gaussian") 
summary(mdl_logbmi)
mdl_logbmi$aic

anova(mdl_bmi,mdl_logbmi)

mdl_sqrbmi=svyglm(diff_age~bmi+sqrt(bmi),design = design,family = "gaussian") 
summary(mdl_sqrbmi)
mdl_sqrbmi$aic

anova(mdl_bmi,mdl_sqrbmi)

mdl_bmisp=svyglm(diff_age~ns(bmi,knots=c(25,30,35,40)),design = design,family = "gaussian")
summary(mdl_bmisp)
mdl_bmisp$aic

anova(mdl_bmi,mdl_bmisp)

mdl_bmisp2=svyglm(diff_age~ns(bmi,knots=c(25,30,35)),design = design,family = "gaussian")
summary(mdl_bmisp2)
mdl_bmisp2$aic

anova(mdl_bmisp,mdl_bmisp2)
anova(mdl_bmi,mdl_bmisp2)


#bmi_cat
mdl_bmicat=svyglm(diff_age~bmi_cat,design = design,family = "gaussian")
summary(mdl_bmicat)
mdl_bmicat$aic

#waist_cat
mdl_waistcat=svyglm(diff_age~waist_cat,design = design,family = "gaussian")
summary(mdl_waistcat)
mdl_waistcat$aic

#waist.height_cat
mdl_whcat=svyglm(diff_age~waist.height_cat,design = design,family = "gaussian")
summary(mdl_whcat)
mdl_whcat$aic

#multimorbidity
mdl_mult=svyglm(diff_age~multimorbidity,design = design)
summary(mdl_mult)
mdl_mult$aic

#multimorbidity_plus
mdl_multplus=svyglm(diff_age~multimorbidity_plus,design = design)
summary(mdl_multplus)
mdl_multplus$aic

#greek
heartage$greek=ifelse(is.na(heartage$birthplace_cat),NA,
                      ifelse(heartage$birthplace_cat=="Greece or Cyprus",1,0))
heartage$greek=factor(heartage$greek,levels = c(0,1),labels = c("Other","Greece or Cyprus"))
design=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage,nest = T)

mdl_greek=svyglm(diff_age~greek,design = design)
summary(mdl_greek)
mdl_greek$aic

anova(mdl_greek,mdl_birth)

#PA
mdl_pa=svyglm(diff_age~PA,design = design,family = "gaussian")
summary(mdl_pa)
mdl_pa$aic

#active
mdl_active=svyglm(diff_age~active,design = design,family = "gaussian")
summary(mdl_active)
mdl_active$aic


#----------------------------------------------#
#---------------Multivariate models--------------#
#----------------------------------------------#


summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab,design = design,family = "gaussian"))

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies,design = design,family = "gaussian"))

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima,design = design,family = "gaussian"))
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies,design = design,family = "gaussian")) #oriaka statistika shmantikh

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+single,design = design,family = "gaussian")) #mh statistika shmantikh
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+single,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima,design = design,family = "gaussian")) #oriaka statistika shmantikh

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+birthplace_cat,design = design,family = "gaussian")) #mh statistika shmantikh

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+urban,design = design,family = "gaussian")) #mh statistika shmantikh

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+area2,design = design,family = "gaussian")) #statistika shmantikh
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+area2,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima,design = design,family = "gaussian")) #oriaka statistika shmantikh

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+area2+depressed,design = design,family = "gaussian")) #μη statistika shmantikh
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+area2,design = design,family = "gaussian")) #statistika shmantikh

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+area2+waist.height_cat,design = design,family = "gaussian")) #statistika shmantikh

#summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+area2+ns(bmi,knots = c(25,30,35))+waist.height_cat,design = design,family = "gaussian")) #statistika shmantikh
#anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+area2+ns(bmi,knots = c(25,30,35))+waist.height_cat,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+eisodima+area2+ns(bmi,knots = c(25,30,35)),design = design,family = "gaussian"))


#ejairoume to 'eisodima' kai
#elegxoume tis metablhtes pou aporricame mexri twra
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+single,design = design,family = "gaussian")) 
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+birthplace_cat,design = design,family = "gaussian")) 
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+urban,design = design,family = "gaussian")) 
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+depressed,design = design,family = "gaussian")) 
#oles einai mh shmantikes


summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+PA,design = design,family = "gaussian")) #mh statistika shmantikh
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+PA,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat,design = design,family = "gaussian")) 
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active,design = design,family = "gaussian")) 
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat,design = design,family = "gaussian")) 

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity,design = design,family = "gaussian")) 
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+ns(bmi,knots = c(25,30,35))+waist.height_cat+active+multimorbidity,design = design,family = "gaussian")$aic
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity_plus,design = design,family = "gaussian")) 
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity_plus,design = design,family = "gaussian")$aic


#h 'active' den einai pleon statistika shmantikh alla thn kratame
#elegxoume oles tiw mh statistika shmantikes metablhtes jana
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+single,design = design,family = "gaussian"))
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+eisodima,design = design,family = "gaussian"))
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+urban,design = design,family = "gaussian"))
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+birthplace_cat,design = design,family = "gaussian"))
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed,design = design,family = "gaussian"))
#mono h 'depressed' einai statistika shmantikh

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed,design = design,family = "gaussian"))

main_effect_model=svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed,design = design,family = "gaussian")
summary(main_effect_model)
main_effect_model$aic


tbl_regression(main_effect_model,intercept = T,estimate_fun = label_style_sigfig(digits = 4),pvalue_fun = label_style_pvalue(digits = 2)) |>
  modify_header(label="**Variables**",estimate="**Coefficient**",p.value="**Pr(>|t|)**") |>
  bold_p() |>
  bold_labels() |>
  modify_column_unhide(column = std.error) |>
  modify_caption("**Table 13.** Weighted linear regression main effect model .") |>
  as_gt()|>
  gt::gtsave(filename = "table_main_effects.docx")



age_seq <- seq(min(heartage$age, na.rm = TRUE), 
               max(heartage$age, na.rm = TRUE), 
               length.out = 100)
newdata <- data.frame(
  age=age_seq,
  gender = "male",  # άντρας
  tobacco = "No smoker",  # μη καπνιστές
  final_diab = "No",  # μη διαβητικοί
  studies = "up to primary",  # πρωτοβάθμια εκπαίδευση
  area2 = "Αττική",  # περιοχή Αττικής
  waist.height_cat = "Normal",  # όχι υπέρβαροι
  active = "<150",  # ενεργοί
  multimorbidity = "No",  # χωρίς πολυνοσηρότητα
  depressed = "No"  # χωρίς κατάθλιψη
)

predictions <- predict(main_effect_model, newdata = newdata,type="response")
plot_data=data.frame(age=newdata$age,diff_age=predictions)
plot_data$conf.low=plot_data$diff_age.response - 1.96*plot_data$diff_age.SE
plot_data$conf.high=plot_data$diff_age.response + 1.96*plot_data$diff_age.SE
ggplot(plot_data, aes(x = age, y = diff_age.response)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "blue") +
  geom_line(color = "blue", size = 1.2) +
  labs(
    x = "Πραγματική ηλικία (έτη)",
    y = "Διαφορά ηλικίας της καρδιάς με πραγματική",
    title = "Πρόβλεψη διαφοράς ηλικίας καρδιάς ανά ηλικία για baseline μεταβλητές") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
  )


#----------------------------------------------#
#------------------Interactions----------------#
#----------------------------------------------#


summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4),design = design,family = "gaussian")) #statistika shmantiko
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4),design = design,family = "gaussian")$aic
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4),design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed,design = design,family = "gaussian"))
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*active,design = design,family = "gaussian")) #statistika shmantiko
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*active,design = design,family = "gaussian")$aic
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*tobacco,design = design,family = "gaussian")) #statistika shmantiko
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*tobacco,design = design,family = "gaussian")$aic
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*area2,design = design,family = "gaussian")) #statistika shmantiko
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*area2,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed,design = design,family = "gaussian"))
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*area2,design = design,family = "gaussian")$aic
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*studies,design = design,family = "gaussian")) #statistika shmantiko
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*studies,design = design,family = "gaussian")$aic
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*multimorbidity,design = design,family = "gaussian")) #statistika shmantiko
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*multimorbidity,design = design,family = "gaussian")$aic
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+active*area2,design = design,family = "gaussian")) #mh statistika shmantiko
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+urban*active,design = design,family = "gaussian")) #mh statistika shmantiko
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+multimorbidity*urban,design = design,family = "gaussian")) #mh statistika shmantiko
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+multimorbidity*active,design = design,family = "gaussian")) #mh statistika shmantiko
summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+area2*depressed,design = design,family = "gaussian")) #mh statistika shmantiko

#summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed
 #              +gender*multimorbidity
  #             +gender*studies
   #            +gender*tobacco,design = design,family = "gaussian")) 
#svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*multimorbidity+gender*studies+gender*tobacco,design = design,family = "gaussian")$aic

#summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed
 #              +gender*multimorbidity
  #             +gender*studies
   #            +gender*tobacco
    #           +gender*active,design = design,family = "gaussian")) 
#svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*multimorbidity+gender*studies+gender*tobacco+gender*active,design = design,family = "gaussian")$aic

#summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed
 #              +gender*multimorbidity
  #             +gender*studies
   #            +gender*tobacco
    #           +gender*area2,design = design,family = "gaussian")) 

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4),design = design,family = "gaussian"))
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4),design = design,family = "gaussian")$aic
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4),design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed,design = design,family = "gaussian"))

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity,design = design,family = "gaussian"))
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4),design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity,design = design,family = "gaussian"))
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity,design = design,family = "gaussian")$aic

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies,design = design,family = "gaussian"))
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies,design = design,family = "gaussian"))
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies,design = design,family = "gaussian")$aic

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*tobacco,design = design,family = "gaussian"))
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*tobacco,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies,design = design,family = "gaussian"))
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*tobacco,design = design,family = "gaussian")$aic

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*active,design = design,family = "gaussian"))
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*active,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies,design = design,family = "gaussian"))
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*active,design = design,family = "gaussian")$aic

summary(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*area2,design = design,family = "gaussian"))
anova(svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*area2,design = design,family = "gaussian"),svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies,design = design,family = "gaussian"))
svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed+gender*ns(age,df=4)+gender*multimorbidity+gender*studies+gender*area2,design = design,family = "gaussian")$aic



####### FINAL MODEL #########

final_model=svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed
               +gender*ns(age,df=4)
               +gender*multimorbidity
               +gender*studies,design = design,family = "gaussian")
summary(final_model)
final_model$aic

tbl_regression(final_model,intercept = T,estimate_fun = label_style_sigfig(digits = 4),pvalue_fun = label_style_pvalue(digits = 2)) |>
  modify_header(label="**Variables**",estimate="**Coefficient**",p.value="**Pr(>|t|)**") |>
  bold_p() |>
  bold_labels() |>
  modify_column_unhide(column = std.error) |>
  modify_caption("**Table 14.** Weighted linear regression model .") |>
  as_gt()|>
  gt::gtsave(filename = "table_wglm_model.docx")


library(foreign)
library(multcomp)

names(coef(final_model))
#
summary(glht(final_model, linfct = c("genderfemale + genderfemale:multimorbidityYes = 0")))
biostat3::lincom(final_model,"genderfemale + genderfemale:multimorbidityYes")
#
summary(glht(final_model, linfct = c("multimorbidityYes + genderfemale:multimorbidityYes = 0")))
#
summary(glht(final_model, linfct = c("multimorbidityYes= 0")))
#




heartage$newstudies=ifelse(is.na(heartage$studies),NA,
                           ifelse(heartage$studies=="secondary or postsecondary",1,
                                  ifelse(heartage$studies=="university or higher",2,0)))
heartage$newstudies=factor(heartage$newstudies,levels = 0:2,labels = c("primary","secondary","higher"))
design=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage,nest = T)



final_model=svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+newstudies+area2+waist.height_cat+active+multimorbidity+depressed
                   +gender*ns(age,df=4)
                   +gender*multimorbidity
                   +gender*newstudies,design = design,family = "gaussian")
summary(final_model)

names(coef(final_model))
#
summary(glht(final_model, linfct = c("newstudiessecondary + genderfemale:newstudiessecondary = 0")))
#
summary(glht(final_model, linfct = c("newstudieshigher + genderfemale:newstudieshigher = 0")))
#


final_model=svyglm(diff_age~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed
                   +gender*ns(age,df=4)
                   +gender*multimorbidity
                   +gender*studies,design = design,family = "gaussian")
summary(final_model)


age_seq <- seq(min(heartage$age, na.rm = TRUE), 
               max(heartage$age, na.rm = TRUE), 
               length.out = 100)
###graph about gander and real age interaction###
#male
newdatamale <- data.frame(
  age=age_seq,
  gender = "male",  # άντρας
  tobacco = "No smoker",  # μη καπνιστές
  final_diab = "No",  # μη διαβητικοί
  studies = "up to primary",  # πρωτοβάθμια εκπαίδευση
  area2 = "Αττική",  # περιοχή Αττικής
  waist.height_cat = "Normal",  # όχι υπέρβαροι
  active = "<150",  # ενεργοί
  multimorbidity = "No",  # χωρίς πολυνοσηρότητα
  depressed = "No"  # χωρίς κατάθλιψη
)

predictions_male <- predict(final_model, newdata = newdatamale,type="response")
plot_data_male=data.frame(age=newdatamale$age,diff_age=predictions_male)
ggplot(plot_data_male, aes(x = age, y = diff_age.response)) +
  geom_line(color = "blue", size = 1.2) +
  labs(
    x = "Πραγματική ηλικία (έτη)",
    y = "Διαφορά ηλικίας της καρδιάς με πραγματική",
    title = "Πρόβλεψη διαφοράς ηλικίας καρδιάς ανά ηλικία για baseline μεταβλητές") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
  )

#female
newdatafemale <- data.frame(
  age=age_seq,
  gender = "female",  # άντρας
  tobacco = "No smoker",  # μη καπνιστές
  final_diab = "No",  # μη διαβητικοί
  studies = "up to primary",  # πρωτοβάθμια εκπαίδευση
  area2 = "Αττική",  # περιοχή Αττικής
  waist.height_cat = "Normal",  # όχι υπέρβαροι
  active = "<150",  # ενεργοί
  multimorbidity = "No",  # χωρίς πολυνοσηρότητα
  depressed = "No"  # χωρίς κατάθλιψη
)

predictions_female <- predict(final_model, newdata = newdatafemale,type="response")
plot_data_female=data.frame(age=newdatafemale$age,diff_age=predictions_female)
ggplot(plot_data_female, aes(x = age, y = diff_age.response)) +
  geom_line(color = "orange", size = 1.2) +
  labs(
    x = "Πραγματική ηλικία (έτη)",
    y = "Διαφορά ηλικίας της καρδιάς με πραγματική",
    title = "Πρόβλεψη διαφοράς ηλικίας καρδιάς ανά ηλικία για baseline μεταβλητές") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
  )


plot_data_male$gender="male"
plot_data_male$conf.low=plot_data_male$diff_age.response - 1.96*plot_data_male$diff_age.SE
plot_data_male$conf.high=plot_data_male$diff_age.response + 1.96*plot_data_male$diff_age.SE
plot_data_female$gender="female"
plot_data_female$conf.low=plot_data_female$diff_age.response - 1.96*plot_data_female$diff_age.SE
plot_data_female$conf.high=plot_data_female$diff_age.response + 1.96*plot_data_female$diff_age.SE
combined_data <- rbind(plot_data_male, plot_data_female)
ggplot(combined_data, aes(x = age, y = diff_age.response, color = gender,fill = gender)) +
  geom_line(size = 1.2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), 
              alpha = 0.2, 
              color = NA,show.legend = FALSE) + 
  scale_color_manual(values = c("male" = "blue", "female" = "orange")) +
  scale_fill_manual(values = c("male" = "blue", "female" = "orange")) +
  labs(
    x = "Πραγματική ηλικία (έτη)",
    y = "Διαφορά ηλικίας της καρδιάς με πραγματική",
    title = "Πρόβλεψη διαφοράς ηλικίας καρδιάς ανά ηλικία μεταξύ αντρών και γυναικών",
    color = "Φύλο"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "bottom"
  )

#












































#wedding
summary(svyglm(diff_age~wedding,design = design,family = "gaussian"))$aic #p-value ola statistika shmantika

#partners
summary(svyglm(diff_age~partners,design = design,family = "gaussian")) #p-value=0.0433 oriaka statistika shmantiko

#kids
summary(svyglm(diff_age~kids,design = design,family = "gaussian")) #p-value<2e-16

#nationality_greek
summary(svyglm(diff_age~nationality_greek,design = design,family = "gaussian")) #p-value<2e-16

#school_years
summary(svyglm(diff_age~school_years,design = design,family = "gaussian")) #p-value=0.283

#employed (instead of 'job_status')
summary(svyglm(diff_age~employed,design = design,family = "gaussian")) #p-value mh statistika shmantiko gia tous ergazomenous

#worked_and_paid --> 2899 NAs
summary(svyglm(diff_age~worked_and_paid,design = design,family = "gaussian")) #p-value=0.252

#last_job_type
summary(svyglm(diff_age~last_job_type,design = design,family = "gaussian")) #p-value ola statistika shmantika

#job_contract_type
summary(svyglm(diff_age~job_contract_type,design = design,family = "gaussian")) #p-value ena mono mh statistika shmantiko

#full_time
summary(svyglm(diff_age~full_time,design = design,family = "gaussian")) #p-value statistika shmantiko

#insurance_covered
summary(svyglm(diff_age~insurance_covered,design = design,family = "gaussian")) #p-value=0.039

#origin
summary(svyglm(diff_age~origin,design = design,family = "gaussian")) #p-value oxi ola statistika shmantika

#anergos
summary(svyglm(diff_age~anergos,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#e_height_value
summary(svyglm(diff_age~e_height_value,design = design,family = "gaussian")) #p-value<2e-16

#e_weight_value
summary(svyglm(diff_age~e_weight_value,design = design,family = "gaussian")) #p-value<2e-16

#e_waist_value
summary(svyglm(diff_age~e_waist_value,design = design,family = "gaussian")) #p-value mh statistika shmantiko

#e_rightarm_value
summary(svyglm(diff_age~e_rightarm_value,design = design,family = "gaussian")) #p-value=0.36

#e_leftarm_value
summary(svyglm(diff_age~e_leftarm_value,design = design,family = "gaussian")) #p-value=0.171

#e_perixeiridas
summary(svyglm(diff_age~e_perixeiridas,design = design,family = "gaussian")) #p-value ola statistika shmantika

#hours_n
summary(svyglm(diff_age~hours_n,design = design,family = "gaussian")) #p-value=0.0591 oriaka mh statistika shmantiko

#farmako_diab
summary(svyglm(diff_age~farmako_diab,design = design,family = "gaussian")) #p-value<2e-16

#insoulini
summary(svyglm(diff_age~insoulini,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#final_diab (instead of `glycose`,`reported_diabetes`,`ind_diab`,`HbA1c`)
summary(svyglm(diff_age~final_diab,design = design,family = "gaussian")) #p-value<2e-16

#chol
summary(svyglm(diff_age~chol,design = design,family = "gaussian")) #p-value<2e-16

#hdl
summary(svyglm(diff_age~hdl,design = design,family = "gaussian")) #p-value<2e-16

#ldl
summary(svyglm(diff_age~ldl,design = design,family = "gaussian")) #p-value<2e-16

#trigl
summary(svyglm(diff_age~trigl,design = design,family = "gaussian")) #p-value<2e-16

#ast
summary(svyglm(diff_age~ast,design = design,family = "gaussian")) #p-value=0.00107

#alt
summary(svyglm(diff_age~alt,design = design,family = "gaussian")) #p-value=0.246

#ggt
summary(svyglm(diff_age~ggt,design = design,family = "gaussian")) #p-value poly statistika shmantiko


#cholesterine

#hypertension

#e_pieseis_average_a
summary(svyglm(diff_age~e_pieseis_average_a,design = design,family = "gaussian")) #p-value<2e-16

#e_pieseis_average_b
summary(svyglm(diff_age~e_pieseis_average_b,design = design,family = "gaussian")) #p-value<2e-16

#trt_htn
summary(svyglm(diff_age~trt_htn,design = design,family = "gaussian")) #p-value<2e-16

#myocardial
summary(svyglm(diff_age~myocardial,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#coronary
summary(svyglm(diff_age~coronary,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#bypass
summary(svyglm(diff_age~bypass,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#stroke
summary(svyglm(diff_age~stroke,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#afib
summary(svyglm(diff_age~afib,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#rheumatoid
summary(svyglm(diff_age~rheumatoid,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#lupus
summary(svyglm(diff_age~lupus,design = design,family = "gaussian")) #p-value=0.638

#osteoporosis
summary(svyglm(diff_age~osteoporosis,design = design,family = "gaussian")) #p-value=4e-11

#asthma
summary(svyglm(diff_age~asthma,design = design,family = "gaussian")) #p-value=0.0997

#copd
summary(svyglm(diff_age~copd,design = design,family = "gaussian")) #p-value statistika shmantiko

#allergic_rinitis
summary(svyglm(diff_age~allergic_rinitis,design = design,family = "gaussian")) #p-value=0.0675

#tubercolosis
summary(svyglm(diff_age~tubercolosis,design = design,family = "gaussian")) #p-value=0.213

#sleep_apnoea
summary(svyglm(diff_age~sleep_apnoea,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#cancer
summary(svyglm(diff_age~cancer,design = design,family = "gaussian")) #p-value statistika shmantiko

#lemphoma
summary(svyglm(diff_age~lemphoma,design = design,family = "gaussian")) #p-value=0.235

#depression
summary(svyglm(diff_age~depression,design = design,family = "gaussian")) #p-value statistika shmantiko

#other
summary(svyglm(diff_age~other,design = design,family = "gaussian")) #p-value=0.67

#bronchitis
summary(svyglm(diff_age~bronchitis,design = design,family = "gaussian")) #p-value=0.214

#thyro
summary(svyglm(diff_age~thyro,design = design,family = "gaussian")) #p-value=0.138

#health_opinion
summary(svyglm(diff_age~health_opinion,design = design,family = "gaussian")) #p-value ola statistika shmantika

#chronic
summary(svyglm(diff_age~chronic,design = design,family = "gaussian")) #p-value<2e-16

#digouanidia
summary(svyglm(diff_age~digouanidia,design = design,family = "gaussian")) #p-value<2e-16

#soulfonamidia
summary(svyglm(diff_age~soulfonamidia,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#sunduasmoi
summary(svyglm(diff_age~sunduasmoi,design = design,family = "gaussian")) #p-value<2e-16

#aglukosidasi
summary(svyglm(diff_age~aglukosidasi,design = design,family = "gaussian")) #p-value=0.0271

#theiazolidinediones
summary(svyglm(diff_age~theiazolidinediones,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#DPP4
summary(svyglm(diff_age~DPP4,design = design,family = "gaussian")) #p-value<2e-16

#alla_farmaka
summary(svyglm(diff_age~alla_farmaka,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#GLP1
summary(svyglm(diff_age~GLP1,design = design,family = "gaussian")) #p-value statistika shmantiko

#SGLT2
summary(svyglm(diff_age~SGLT2,design = design,family = "gaussian")) #p-value<2e-16

#insoulin_fast
summary(svyglm(diff_age~insulin_fast,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#insoulin_mixed
summary(svyglm(diff_age~insulin_mixed,design = design,family = "gaussian")) #p-value=0.0272

#insulin_long
summary(svyglm(diff_age~insulin_long,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#statin
summary(svyglm(diff_age~statin,design = design,family = "gaussian")) #p-value<2e-16

#ezetimibe
summary(svyglm(diff_age~ezetimibe,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#fibrates
summary(svyglm(diff_age~fibrates,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#omega3
summary(svyglm(diff_age~omega3,design = design,family = "gaussian")) #p-value poly statistika shmantiko

#ind_col
summary(svyglm(diff_age~ind_col,design = design,family = "gaussian")) #p-value<2e-16


#----------------------------------------------#
#-------------Multivariate models------------#
#----------------------------------------------#

mdl_full=svyglm(diff_age~age+gender+studies+wedding+partners+kids+nationality_greek+employed+last_job_type+job_contract_type+full_time+insurance_covered+area+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+farmako_diab+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+afib+rheumatoid+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates+omega3+ind_col,design = design,family = "gaussian")
summary(mdl_full)

+alla_farmaka

#backward selection --> premove=0.10

#remove `afib`
summary(svyglm(diff_age~age+gender+studies+wedding+partners+kids+nationality_greek+employed+last_job_type+job_contract_type+full_time+insurance_covered+area+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+farmako_diab+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+rheumatoid+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates+omega3+ind_col,design = design,family = "gaussian"))
#remove `job_contract_type`
summary(svyglm(diff_age~age+gender+studies+wedding+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+area+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+farmako_diab+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+rheumatoid+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates+omega3+ind_col,design = design,family = "gaussian"))
#remove `rheumatoid`
summary(svyglm(diff_age~age+gender+studies+wedding+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+area+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+farmako_diab+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates+omega3+ind_col,design = design,family = "gaussian"))
#remove `area`
summary(svyglm(diff_age~age+gender+studies+wedding+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+farmako_diab+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates+omega3+ind_col,design = design,family = "gaussian"))
#remove `studies`
summary(svyglm(diff_age~age+gender+wedding+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+farmako_diab+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates+omega3+ind_col,design = design,family = "gaussian"))
#remove `farmako_diab`
summary(svyglm(diff_age~age+gender+wedding+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates+omega3+ind_col,design = design,family = "gaussian"))
#remove `wedding`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates+omega3+ind_col,design = design,family = "gaussian"))
#remove `omega3`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+statin+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `statin`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+eisodima+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `eisodima`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+last_job_type+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `last_job_type`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+e_perixeiridas+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `e_perixeiridas`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_height_value+e_weight_value+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `e_height_value`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_weight_value+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+stroke+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `stroke`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_weight_value+insoulini+final_diab+chol+hdl+ldl+trigl+ast+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `ast`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_weight_value+insoulini+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+digouanidia+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `digouanidia`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_weight_value+insoulini+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+insulin_long+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `insulin_long`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_weight_value+insoulini+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+osteoporosis+copd+sleep_apnoea+cancer+depression+health_opinion+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `copd`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+birthplace_cat+origin+single+anergos+e_weight_value+insoulini+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+osteoporosis+sleep_apnoea+cancer+depression+health_opinion+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `birthplace_cat`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+origin+single+anergos+e_weight_value+insoulini+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+osteoporosis+sleep_apnoea+cancer+depression+health_opinion+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `insoulini`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+osteoporosis+sleep_apnoea+cancer+depression+health_opinion+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `health_opinion`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+osteoporosis+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `osteoporosis`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+insulin_mixed+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `insulin_mixed`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+employed+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `employed`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+bypass+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `bypass`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+coronary+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `coronary`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+trigl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `trigl`
summary(svyglm(diff_age~age+gender+partners+kids+nationality_greek+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `kids`
summary(svyglm(diff_age~age+gender+partners+nationality_greek+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+theiazolidinediones+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `theiazolidinediones`
summary(svyglm(diff_age~age+gender+partners+nationality_greek+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+sleep_apnoea+cancer+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `cancer`
summary(svyglm(diff_age~age+gender+partners+nationality_greek+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+sleep_apnoea+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `sleep_apnoea`
summary(svyglm(diff_age~age+gender+partners+nationality_greek+full_time+insurance_covered+origin+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `origin`
summary(svyglm(diff_age~age+gender+partners+nationality_greek+full_time+insurance_covered+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `nationality_greek`
summary(svyglm(diff_age~age+gender+partners+full_time+insurance_covered+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+depression+chronic+soulfonamidia+sunduasmoi+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `sunduasmoi`
summary(svyglm(diff_age~age+gender+partners+full_time+insurance_covered+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+depression+chronic+soulfonamidia+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates++ind_col,design = design,family = "gaussian"))
#remove `fibrates`
summary(svyglm(diff_age~age+gender+partners+full_time+insurance_covered+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+depression+chronic+soulfonamidia+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+ind_col,design = design,family = "gaussian"))
#remove `ind_col`
summary(svyglm(diff_age~age+gender+partners+full_time+insurance_covered+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+depression+chronic+soulfonamidia+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe,design = design,family = "gaussian"))
#remove `insurance_covered`
summary(svyglm(diff_age~age+gender+partners+full_time+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+depression+chronic+soulfonamidia+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe,design = design,family = "gaussian"))
#remove `soulfonamidia`
summary(svyglm(diff_age~age+gender+partners+full_time+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+myocardial+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe,design = design,family = "gaussian"))
#remove `myocardial`
summary(svyglm(diff_age~age+gender+partners+full_time+single+anergos+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe,design = design,family = "gaussian"))
#remove `anergos`
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe,design = design,family = "gaussian"))

#forward selection --> pin=0.10

#insert `afib` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+afib,design = design,family = "gaussian"))
#insert `job_contract_type` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+job_contract_type,design = design,family = "gaussian"))
#insert `rheumatoid` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+rheumatoid,design = design,family = "gaussian"))
#insert `area` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+area,design = design,family = "gaussian"))
#insert `studies` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+studies,design = design,family = "gaussian"))
#insert `farmako_diab` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+farmako_diab,design = design,family = "gaussian"))
#insert `wedding` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+wedding,design = design,family = "gaussian"))
#insert `omega3` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+omega3,design = design,family = "gaussian"))
#insert `statin` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+statin,design = design,family = "gaussian"))
#insert `eisodima` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+eisodima,design = design,family = "gaussian"))
#insert `last_job_type` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+last_job_type,design = design,family = "gaussian"))
#insert `e_perixeiridas` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+e_perixeiridas,design = design,family = "gaussian"))
#insert `e_height_value` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+e_height_value,design = design,family = "gaussian"))
#insert `stroke` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+stroke,design = design,family = "gaussian"))
#insert `ast` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+ast,design = design,family = "gaussian"))
#insert `digouanidia` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+digouanidia,design = design,family = "gaussian"))
#insert `insulin_long` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+insulin_long,design = design,family = "gaussian"))
#insert `copd` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+copd,design = design,family = "gaussian"))
#insert `birthplace_cat` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+birthplace_cat,design = design,family = "gaussian"))
#insert `insoulini` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+insoulini,design = design,family = "gaussian"))
#insert `health_opinion` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+health_opinion,design = design,family = "gaussian"))
#insert `osteoporosis` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+osteoporosis,design = design,family = "gaussian"))
#insert `insulin_mixed` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+insulin_mixed,design = design,family = "gaussian"))
#insert `employed` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+employed,design = design,family = "gaussian"))
#insert `bypass` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+bypass,design = design,family = "gaussian"))
#insert `coronary` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+coronary,design = design,family = "gaussian"))
#insert `trigl` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+trigl,design = design,family = "gaussian"))
#insert `kids` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+kids,design = design,family = "gaussian"))
#insert `theiazolidinediones`
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+theiazolidinediones,design = design,family = "gaussian"))
#insert `cancer` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+cancer,design = design,family = "gaussian"))
#insert `sleep_apnoea` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+sleep_apnoea,design = design,family = "gaussian"))
#insert `origin` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+origin,design = design,family = "gaussian"))
#insert `nationality_greek` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+nationality_greek,design = design,family = "gaussian"))
#insert `sunduasmoi` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+sunduasmoi,design = design,family = "gaussian"))
#insert `fibrates` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+fibrates,design = design,family = "gaussian"))
#insert `ind_col` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+ind_col,design = design,family = "gaussian"))
#insert `insurance_covered` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+insurance_covered,design = design,family = "gaussian"))
#insert `soulfonamidia` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+soulfonamidia,design = design,family = "gaussian"))
#insert `myocardial` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+myocardial,design = design,family = "gaussian"))
#insert `anergos` --> Reject
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+anergos,design = design,family = "gaussian"))



#insert `theiazolidinediones`
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+theiazolidinediones,design = design,family = "gaussian"))
#insert `theiazolidinediones`+`myocardial`
summary(svyglm(diff_age~age+gender+partners+full_time+single+e_weight_value+final_diab+chol+hdl+ldl+ggt+tobacco+e_pieseis_average_a+e_pieseis_average_b+trt_htn+depression+chronic+aglukosidasi+DPP4+GLP1+SGLT2+insulin_fast+ezetimibe+theiazolidinediones+myocardial,design = design,family = "gaussian"))


agevector=seq(min(heartage$age),max(heartage$age),by=0.1)
mdl_age2=svyglm(diff_age~age+I(age^2),design = design,family = "gaussian") 
age2_pred=predict(mdl_age2,newdata = list(age=agevector))
mdl_agesp=svyglm(diff_age~ns(age,df=4),design = design,family = "gaussian")
agesp_pred=predict(mdl_agesp,newdata = list(age=agevector))
age_pred=predict(mdl_age,newdata = list(age=agevector))

plot(diff_age~age,data = heartage,col="grey")
lines(age2_pred~agevector,lwd=2,col="red")
lines(agesp_pred~agevector,lwd=2,col="blue")
points(age_pred~agevector,lwd=2,col="black")
