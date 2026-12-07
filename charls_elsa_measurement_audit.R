source("read_elsa.R")
invisible(capture.output(source("charls_elsa_followup_sensitivity.R")))
hc <- readmod("Harmonized CHARLS/H_CHARLS_D_Data/H_CHARLS_D_Data.dta",c("ID","r1iwy","r1iwm","r3iwy","r3iwm","r3iwstat"))
ee <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "gh_elsa_h.dta"),col_select=c(idauniq,r4iwy,r4iwm,r6iwy,r6iwm,r4iwnrsy,r4iwnrsm,r6iwnrsy,r6iwnrsm,r6iwstat))
nc <- readmod("2015/Blood/Blood.dta",c("ID","bl_fasting"))
cc <- readmod("2011/Blood_20140429/Blood_20140429.dta",c("ID","qc1_va003"))
ne <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "wave_6_elsa_nurse_data_v2.dta"),col_select=c(idauniq,samptak,BSOUTC,fastelig))
rawc <- readmod("2015/CHARLS2015r/Health_Status_and_Functioning.dta",c("ID","da007_2_","da007_w2_1_2_","da007_w2_2_2_","zda007_2_"))
rawe <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "wave_6_elsa_data_eul.dta"),col_select=c(idauniq,hedawch,hedacch,hediach,hedimch))
for(q in list(hc$r3iwstat,ee$r6iwstat,ne$samptak,ne$BSOUTC,nc$bl_fasting,cc$qc1_va003,rawc$da007_2_,rawc$da007_w2_1_2_,rawc$da007_w2_2_2_,rawe$hedawch,rawe$hedacch,rawe$hediach,rawe$hedimch))print(attr(q,"labels"))
c0 <- which(h$r1agey>=50 & h$x>=cut & h$r1dyslipe==0)
e0 <- which(e$r4agey>=50 & e4>=4.1 & e$r4hchole==0)
C <- data.frame(x=h$x[c0]/38.67,y=h$y[c0]/38.67,dx=h$r3dyslipe[c0],status=hc$r3iwstat[match(h$ID[c0],hc$ID)],blood=h$ID[c0]%in%nc$ID)
E <- data.frame(x=e4[e0],y=e6[e0],dx=e$r6hchole[e0],status=ee$r6iwstat[e0],blood=ne$samptak[match(e$idauniq[e0],ne$idauniq)])
for(a in list(C,E)) {
 valid<-with(a,!is.na(y)&y>0)
 cat("status by valid lipid\n"); print(table(a$status,valid,useNA="always"));print(table(a$blood,valid,useNA="always"))
 print(quantile(with(a,y[valid]-x[valid]),c(.1,.25,.5,.75,.9)))
}
for (n in names(rawc)[-1])print(table(rawc[[n]][match(h$ID[c0],rawc$ID)],C$dx,useNA="always"))
for (n in names(rawe)[-1])print(table(rawe[[n]][match(e$idauniq[e0],rawe$idauniq)],E$dx,useNA="always"))
month <- function(y,m) ifelse(y>=2000 & m %in% 1:12,12*y+m,NA)
ci<-match(h$ID[c0],hc$ID)
print(summary(month(hc$r3iwy[ci],hc$r3iwm[ci])-month(hc$r1iwy[ci],hc$r1iwm[ci])))
with(ee[e0,],{
 print(summary(month(r6iwy,r6iwm)-month(r4iwy,r4iwm)))
 print(summary(month(r6iwnrsy,r6iwnrsm)-month(r4iwnrsy,r4iwnrsm)))
 print(table(sign(month(r6iwnrsy,r6iwnrsm)-month(r6iwy,r6iwm)),useNA="always"))
})
for(i in 1:2){
 a<-list(C,E)[[i]]
 ok<-with(a,!is.na(y)&y>0 & dx%in%0:1)
 r<-ok & !is.na(a$y) & a$y>=4.1
 k<-sum(r & a$dx==0); H<-sum(r)
 print(quantile(a$y[ok]-a$x[ok],c(.1,.25,.5,.75,.9)))
 print(with(a[ok,],table(cut(x,c(4.1,4.4,4.9,5.5,Inf),right=FALSE,include.lowest=TRUE),y>=4.1)))
}
ci<-match(h$ID[c0],rawc$ID)
directC<-ifelse(rawc$da007_2_[ci]%in%1:2,rawc$da007_2_[ci]==1,
 ifelse(rawc$da007_w2_2_2_[ci]%in%1:2,rawc$da007_w2_2_2_[ci]==1,NA))
ei<-match(e$idauniq[e0],rawe$idauniq)
directE<-ifelse(rawe$hedawch[ei]==-1 & rawe$hediach[ei]%in%0:1,rawe$hediach[ei],NA)
for (i in 1:2){
 a<-list(C,E)[[i]]
 r<-which(a$y>=4.1 & a$dx%in%0:1)
 print(table(list(directC,directE)[[i]][r],a$dx[r],useNA="always"))
}
png(file.path(tempdir(), "CHARLS_ELSA_LDL_trajectories.png"),width=2400,height=1500,res=300)
par(mfrow=c(2,2),mar=c(4.2,4.3,2.7,1))
for(i in 1:2){
 a<-list(C,E)[[i]]
 a<-subset(a,y>0 & dx%in%0:1)
 name<-c("CHARLS","ELSA")[i]
 plot(ecdf(a$y-a$x),main=paste(name,"paired LDL-C change"),xlab="Follow-up minus baseline (mmol/L)",ylab="Cumulative proportion",verticals=TRUE,do.points=FALSE,col="#17657B",lwd=2)
 abline(v=0,lty=2,col="gray50")
 fit<-glm(I(y>=4.1)~splines::ns(x,df=3),family=binomial(),data=a)
 grid<-seq(4.1,quantile(a$x,.98),length.out=100)
 pred<-predict(fit,newdata=data.frame(x=grid),type="link",se.fit=TRUE)
 plot(grid,plogis(pred$fit),type="n",ylim=c(0,1),main=paste(name,"repeat elevation"),xlab="Baseline LDL-C (mmol/L)",ylab="Estimated probability")
 polygon(c(grid,rev(grid)),plogis(c(pred$fit-1.96*pred$se.fit,rev(pred$fit+1.96*pred$se.fit))),col="#CBE4EB",border=NA)
 lines(grid,plogis(pred$fit),col="#17657B",lwd=2)
 rug(a$x[a$x<=max(grid)],col=adjustcolor("#17657B",alpha.f=.2))
}
dev.off()
cat("Missing diagnosis LDL by threshold\n")
print(with(C,table(y[!dx%in%0:1 & is.finite(y) & y>0]>=4.1)))
r<-which(C$y>=4.1 & C$dx%in%0:1)
for(n in names(rawc)[-1]){cat(n,"\n");print(table(rawc[[n]][ci[r]],C$dx[r],useNA="always"))}
r<-which(E$y>=4.1 & E$dx%in%0:1)
print(table(rawe$hedawch[ei[r]],directE[r],E$dx[r],useNA="always"))
e_bad <- which(E$y>=4.1 & E$dx==0 & directE==1)
stopifnot(length(e_bad)==5)
print(with(rawe[ei[e_bad],],table(hedawch,hediach,hedimch)))
for(wave in c(4,6)) {
 v<-paste0("r",wave,"hchole")
 print(table(e[[v]][e0[e_bad]],useNA="always"))
}
stopifnot(sum(is.finite(C$y) & C$y>=4.1 & !C$dx%in%0:1)==5)
cat("CHARLS missing LDL excluding deaths:",290-21,
    "minimum additional repeat elevations:",2*87-107-5,
    "joint lower and upper:",87/831,(87+5+269)/831,"\n")
for (a in list(C, E)) {
 valid_ldl <- is.finite(a$y) & a$y > 0
 has_dx <- a$dx %in% 0:1
 observed_high <- valid_ldl & a$y >= 4.1
 missing_ldl <- !valid_ldl & !(a$status %in% 5:6)
 reported_or_unknown <- sum(missing_ldl & !(a$dx %in% 0))
 observed_negative_high <- sum(observed_high & a$dx %in% 0)
 conditional_min <- observed_negative_high / (sum(observed_high) + reported_or_unknown)
 cat("Minimum conditional estimate with observed states fixed:", conditional_min, "\n")
}
cat("ELSA half and all (observed states fixed):",297/(358+142),(297+134)/(358+284),"\n")
elsa_repeat <- which(E$y>=4.1 & E$dx%in%0:1)
elsa_forward <- elsa_repeat[which(rawe$hedawch[ei[elsa_repeat]]==9)]
print(table(confirmation=rawe$hedacch[ei[elsa_forward]],harmonized=E$dx[elsa_forward]))
