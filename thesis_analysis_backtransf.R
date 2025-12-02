#----------------------------------------------#
#------------backward transformation-----------#
#----------------------------------------------#

heartage$positive_diff_age=heartage$diff_age+abs(min(heartage$diff_age,na.rm = T))+1
design=svydesign(ids = ~blockid,strata = ~strata,weights = ~weight_fin,data = heartage,nest = T)

backtransf_model=svyglm(log(positive_diff_age)~ns(age,df=4)+gender+tobacco+final_diab+studies+area2+waist.height_cat+active+multimorbidity+depressed
                        +gender*ns(age,df=4)
                        +gender*multimorbidity
                        +gender*studies,design = design,family = "gaussian")
summary(backtransf_model)

tbl_regression(backtransf_model,intercept = T,estimate_fun = label_style_sigfig(digits = 4),pvalue_fun = label_style_pvalue(digits = 2)) |>
  modify_header(label="**Variables**",estimate="**Coefficient**",p.value="**Pr(>|t|)**") |>
  bold_p() |>
  bold_labels() |>
  modify_column_unhide(column = std.error) |>
  modify_caption("**Table 15.** Weighted linear regression model with transformated deviation.") |>
  as_gt()|>
  gt::gtsave(filename = "table_backtransf_model.docx")
