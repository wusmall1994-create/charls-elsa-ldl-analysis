source("read_elsa.R")
library(haven)
h<-read_elsa(file.path(Sys.getenv("ELSA_DIR"), "gh_elsa_h.dta"),col_select=c(idauniq,r4agey,r4hchole,r6hchole))
n4<-read_elsa(file.path(Sys.getenv("ELSA_DIR"), "wave_4_nurse_data.dta"),col_select=c(idauniq,ldl))
n6<-read_elsa(file.path(Sys.getenv("ELSA_DIR"), "wave_6_elsa_nurse_data_v2.dta"),col_select=c(idauniq,ldl,MedCNJD,NumMeds,all_of(paste0("DrC",1:27))))
x<-n4$ldl[match(h$idauniq,n4$idauniq)]
n6<-n6[match(h$idauniq,n6$idauniq),]
r<-which(h$r4agey>=50 & x>=4.1 & h$r4hchole==0 & n6$ldl>=4.1 & h$r6hchole%in%0:1)
stopifnot(length(r)==358)
d<-n6[r,]
m<-as.matrix(d[paste0("DrC",1:27)])
use<-rowSums(matrix(m %in% c("021201","021202","021200"),nrow=nrow(d)))>0
coded<-rowSums(matrix(grepl("^[0-9]{6}$",m),nrow=nrow(d)))
best<-ifelse(use,"recorded",ifelse(d$MedCNJD==2 | (d$MedCNJD==1 & d$NumMeds>0 & d$NumMeds==coded),"none","unknown"))
print(table(h$r6hchole[r],best,useNA="always"))
