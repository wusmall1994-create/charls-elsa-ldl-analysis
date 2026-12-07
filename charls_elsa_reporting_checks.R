source("read_elsa.R")
invisible(capture.output(source("charls_elsa_diagnosis_followup.R")))
next_obs <- subset(m,r7hchole %in% 0:1)
wave7 <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "wave_7_elsa_data_eul.dta"),col_select=c(idauniq,hedawch,hediach,hedacch))
stopifnot(!anyDuplicated(wave7$idauniq), all(next_obs$idauniq %in% wave7$idauniq))
visit <- merge(next_obs[c("idauniq","r7hchole")],wave7,by="idauniq")
visit <- merge(visit,history,by="idauniq")
print(with(visit,table(hedawch,hediach,hedacch,r7hchole)))
route <- with(visit,ifelse(hedawch %in% -1 & hediach %in% 1,"listed",ifelse(hedawch %in% -1 & hediach %in% 0,"not listed",ifelse(hedawch %in% 9 & hedacch %in% 1,"confirmed",ifelse(hedawch %in% 9 & hedacch %in% 2,"denied","other")))))
affirm <- route %in% c("listed","confirmed")
print(table(route,visit$r7hchole));print(visit[route=="other",c("hedawch","hediach","hedacch")])
print(table(route[affirm & visit$r7hchole==0],visit$r7hcholf[affirm & visit$r7hchole==0]))
edu <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "gh_elsa_h.dta"),col_select=c(idauniq,raeducl,ragender))
weight_check <- function(age,sex,x,y,dx,education,cutoff){
 dat<-data.frame(age,sex=factor(sex),x,y,dx,education=factor(education))
 print(table(dat$education,useNA="ifany"))
 dat<-subset(dat,education %in% c("1","2","3")); dat$education<-droplevels(dat$education)
 dat$observed<-with(dat,!is.na(y) & y>0 & dx %in% 0:1)
 for(form in list(observed~age+sex+x,observed~age+sex+x+education)){
 fit<-glm(form,data=dat,family=binomial())
 weights<-1/fitted(fit)[dat$observed];o<-dat[dat$observed,];hi<-o$y>=cutoff
 print(c(eligible=nrow(dat),observed=nrow(o),conditional=weighted.mean(o$dx[hi]==0,weights[hi]),joint=weighted.mean(hi & o$dx==0,weights),quantile(weights,c(0,.5,.95,1))))
 }
}
cbase<-subset(h,r1agey>=50 & x>=cut & r1dyslipe==0)
with(cbase,weight_check(r1agey,ragender,x,y,r3dyslipe,raeducl,cut))
ebase<-merge(baseline,edu,by="idauniq")
with(ebase,weight_check(r4agey,ragender,x,y,r6hchole,raeducl,4.1))
for(v in list(c(358,434),c(87,107),c(217,321),c(297,358))) print(prop.test(v[1],v[2],correct=FALSE)$conf.int)
