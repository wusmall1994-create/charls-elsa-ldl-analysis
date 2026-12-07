source("read_elsa.R")
invisible(capture.output(source("charls_elsa_followup_sensitivity.R")))
audit <- function(age,sex,x,y,dx0,dx1,male){
 for(t in c(3.4,4.1,4.9)){
  z<-which(age>=50 & dx0==0 & x>=t)
  b<-z[is.finite(y[z]) & y[z]>0]
  o<-b[dx1[b]%in%0:1]
  a<-o[y[o]>=t]
  cat(t,length(z),length(o),length(a),sum(dx1[a]==0),"\n")
  if(t==4.1){
   cat("missing lipid",length(z)-length(b),"missing dx with lipid",length(b)-length(o),"\n")
   for(j in list(z,o,setdiff(z,o))) print(c(n=length(j),age=mean(age[j]),male=sum(sex[j]==male),quantile(x[j],c(.25,.5,.75)),near=sum(x[j]<4.4)))
  }
 }
}
print(attr(e$ragender,"labels"))
audit(h$r1agey,h$ragender,h$x/38.67,h$y/38.67,h$r1dyslipe,h$r3dyslipe,1)
audit(e$r4agey,e$ragender,e4,e6,e$r4hchole,e$r6hchole,1)
