somatiki_driastiriotita <- read_dta("Διπλωματική/data_heartage/somatiki_driastiriotita.dta")

###### DATASET ######
heartage=merge(heartage,somatiki_driastiriotita,by="emenoid")

remove(somatiki_driastiriotita)

heartage$PA=factor(heartage$PA,levels = 1:3,labels = c("walking","medium","intense"))
var_label(heartage$PA)="Physical activity categories"

heartage$active=factor(heartage$active,levels = c(0,1),labels = c("<150","≥150"))
var_label(heartage$active)="Minutes of physical activity based on the WHO definition"