source("read_elsa.R")
invisible(capture.output(source("load_charls.R")))
e <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "gh_elsa_h.dta"), col_select=c(idauniq,r4agey,r6agey,ragender,r4hchole,r6hchole,r8hchole,r4strat,r4clust,r6strat,r6clust))
lab <- function(path) {
 b <- read_elsa(file.path(Sys.getenv("ELSA_DIR"),path),col_select=c(idauniq,ldl))
 stopifnot(!anyDuplicated(b$idauniq))
 b$ldl[match(e$idauniq,b$idauniq)]
}
e4 <- lab("wave_4_nurse_data.dta")
e6 <- lab("wave_6_elsa_nurse_data_v2.dta")
e8 <- lab("wave_8_elsa_nurse_data_eul_v1.dta")
run <- function(age,sex,x,y,dx0,dx1,threshold,blood_weight,cluster,stratum) {
 d <- data.frame(age,sex,x,y,dx0,dx1,blood_weight,cluster,stratum)
 d <- subset(d,age>=50 & x>=threshold & dx0==0)
 d$observed <- with(d,!is.na(y) & y>0 & dx1 %in% 0:1)
 stopifnot(!anyNA(d$sex))
 fit <- glm(observed~age+factor(sex)+x,data=d,family=binomial())
 d$weight <- 1/fitted(fit)
 o <- subset(d,observed)
 both <- subset(o,y>=threshold)
 print(c(baseline=nrow(d),complete=nrow(o),repeat_high=nrow(both),no_diagnosis=sum(both$dx1==0),
 weighted_conditional=weighted.mean(both$dx1==0,both$weight),
 weighted_joint=weighted.mean(o$y>=threshold & o$dx1==0,o$weight)))
 bw <- subset(o,is.finite(blood_weight) & blood_weight>0)
 repeated <- subset(bw,y>=threshold)
 print(c(weighted_complete=nrow(bw), weighted_repeated=nrow(repeated),
 conditional=weighted.mean(repeated$dx1==0,repeated$blood_weight*repeated$weight),
 joint=weighted.mean(bw$y>=threshold & bw$dx1==0,bw$blood_weight*bw$weight)))
 bw <- subset(bw,!is.na(cluster) & !is.na(stratum) & stratum>=0)
 bw$combined <- bw$blood_weight*bw$weight
 bw$high <- bw$y>=threshold
 bw$unreported <- as.integer(bw$dx1==0)
 bw$joint <- as.integer(bw$high & bw$unreported==1)
 options(survey.lonely.psu="adjust",survey.adjust.domain.lonely=TRUE)
 design <- survey::svydesign(ids=~cluster,strata=~stratum,weights=~combined,data=bw,nest=TRUE)
 print(c(design_n=nrow(bw),design_high=sum(bw$high)))
 print(survey::svyciprop(~unreported,subset(design,high),method="logit"))
 print(survey::svyciprop(~joint,design,method="logit"))
}
charls_design <- readmod("2011/household_and_community_questionnaire_data/demographic_background.dta",c("ID","communityID"))
charls_cluster <- charls_design$communityID[match(h$ID_w1,charls_design$ID)]
charls_weight <- readmod("2011/Blood_20140429/Blood_20140429.dta",c("ID","bloodweight"))
elsa_weight <- function(path,var) {
 b <- read_elsa(file.path(Sys.getenv("ELSA_DIR"),path),col_select=all_of(c("idauniq",var)))
 b[[var]][match(e$idauniq,b$idauniq)]
}
run(h$r1agey,h$ragender,h$x,h$y,h$r1dyslipe,h$r3dyslipe,4.1*38.67,charls_weight$bloodweight[match(h$ID_w1,charls_weight$ID)],charls_cluster,rep(1,nrow(h)))
run(e$r4agey,e$ragender,e4,e6,e$r4hchole,e$r6hchole,4.1,elsa_weight("wave_4_nurse_data.dta","w4bldwt"),e$r4clust,e$r4strat)
run(e$r6agey,e$ragender,e6,e8,e$r6hchole,e$r8hchole,4.1,elsa_weight("wave_6_elsa_nurse_data_v2.dta","w6bldwt"),e$r6clust,e$r6strat)
