source("read_elsa.R")
invisible(capture.output(source("load_charls.R")))
w <- readmod("Harmonized CHARLS/H_CHARLS_D_Data/H_CHARLS_D_Data.dta",c("ID","r4iwstat"))
z <- subset(h,r1agey>=50 & x>=cut & y>=cut & r1dyslipe==0 & r3dyslipe==0)
print(table(z$r4dyslipe,w$r4iwstat[match(z$ID,w$ID)],useNA="ifany"))
print(attr(w$r4iwstat,"labels"))
e <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "gh_elsa_h.dta"),col_select=c(idauniq,r4agey,r4hchole,r5hchole,r6hchole,r7hchole,r7iwstat,r6iwnrsy,r6iwnrsm,r7iwy,r7iwm))
lab <- function(f){a<-read_elsa(file.path(Sys.getenv("ELSA_DIR"),f),col_select=c(idauniq,ldl));stopifnot(!anyDuplicated(a$idauniq));a$ldl[match(e$idauniq,a$idauniq)]}
e$x<-lab("wave_4_nurse_data.dta")
e$y<-lab("wave_6_elsa_nurse_data_v2.dta")
a<-subset(e,r4agey>=50 & x>=4.1 & r4hchole==0 & y>0 & r6hchole %in% 0:1)
q<-read_elsa(file.path(Sys.getenv("ELSA_DIR"), "wave_6_elsa_data_eul.dta"),col_select=c(idauniq,hedawch,hedacch,hediach,hedimch))
stopifnot(!anyDuplicated(q$idauniq),!anyDuplicated(a$idauniq),nrow(a)==679,all(a$idauniq %in% q$idauniq))
a<-merge(a,q,by="idauniq",sort=FALSE)
listyes<-a$hedawch %in% -1 & a$hediach %in% 1
confirm<-a$hedawch %in% 9 & a$hedacch %in% 1
a$expanded<-as.integer(a$r6hchole==1 | listyes | confirm)
a$route<-ifelse(listyes,"list",ifelse(confirm,"confirm","other"))
print(with(a,table(y>=4.1,expanded)))
m<-subset(a,y>=4.1 & r6hchole==0)
print(with(subset(m,expanded==1),table(route,hedimch,r5hchole,useNA="ifany")))
for(b in list(m,subset(m,expanded==0))){
print(with(b,table(r7hchole,r7iwstat,useNA="ifany")))
print(with(subset(b,r7hchole %in% 0:1),table((r7iwy-r6iwnrsy)*12+r7iwm-r6iwnrsm>0,useNA="ifany")))
}
print(attr(e$r7iwstat,"labels"))
flags<-read_elsa(file.path(Sys.getenv("ELSA_DIR"), "gh_elsa_h.dta"),col_select=c(idauniq,r6hcholf,r7hcholf,r8hcholf,r9hcholf))
trace<-merge(subset(m,expanded==1),flags,by="idauniq")
print(with(trace,table(route,r6hcholf,r7hcholf,useNA="ifany")))
print(with(trace,table(route,r6hcholf,r8hcholf,useNA="ifany")))
print(with(trace,table(route,r6hcholf,r9hcholf,useNA="ifany")))
hist<-read_elsa(file.path(Sys.getenv("ELSA_DIR"), "gh_elsa_h.dta"),col_select=c(idauniq,matches("^r(7|8|9|10|11)hcholf$")))
hh<-as.matrix(hist[match(trace$idauniq,hist$idauniq),-1])
print(table(trace$route,apply(hh,1,function(x){j<-which(x==3);if(length(j)) names(x)[j[1]] else "unresolved"})))
stopifnot(nrow(z)==87,nrow(m)==297,nrow(trace)==21,all(trace$r6hcholf==6),all(trace$r4hchole==0),all(trace$r5hchole==0))
first_wave<-apply(hh,1,function(x) as.integer(sub("r([0-9]+)hcholf","\\1",names(x)[which(x==3)[1]])))
for(wave in sort(unique(first_wave))){
 file<-list.files(Sys.getenv("ELSA_DIR"),pattern=paste0("^wave_",wave,"_elsa_data_eul.*\\.dta$"),recursive=TRUE,full.names=TRUE)[1]
 tmp<-tempfile(fileext=".dta"); stopifnot(file.copy(file,tmp)); item<-if(wave==10) "henvrhc" else "hedacch"; raw<-read_dta(tmp,col_select=all_of(c("idauniq",item))); unlink(tmp)
 response<-raw[[item]][match(trace$idauniq[first_wave==wave],raw$idauniq)]
 print(wave)
 print(table(response,useNA="always"))
 stopifnot(all(response %in% (if(wave==10) 2:4 else 2)))
}


baseline <- subset(e,r4agey>=50 & x>=4.1 & r4hchole==0)
items <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "wave_4_elsa_data_eul.dta"),col_select=c(idauniq,hedawch,hedacch,hediach,hedimch))
history <- read_elsa(file.path(Sys.getenv("ELSA_DIR"), "gh_elsa_h.dta"),col_select=c(idauniq,r4hcholf,r6iwy,r6iwm,matches("^r(5|6|7|8|9|10|11)hcholf$")))
stopifnot(nrow(baseline)==994,!anyDuplicated(items$idauniq),all(baseline$idauniq %in% items$idauniq))
b <- merge(baseline,items,by="idauniq")
b <- merge(b,history,by="idauniq")
print(table(b$hedawch,b$hediach,useNA="ifany"));print(table(b$hedawch,b$hedacch,useNA="ifany"));print(attr(items$hedawch,"labels"))
pos <- with(b,(hedawch %in% -1 & hediach %in% 1) | (hedawch %in% 9 & hedacch %in% 1))
print(with(b[pos,],table(hedawch,r4hcholf,useNA="ifany")))
ex <- b$idauniq[pos]
for(v in c("r6hchole","expanded")){o<-subset(a,!idauniq %in% ex);print(table(o$y>=4.1,o[[v]]))}
cm <- readmod("Harmonized CHARLS/H_CHARLS_D_Data/H_CHARLS_D_Data.dta",c("ID","r3iwy","r3iwm","r4iwy","r4iwm"))
monthnum <- function(y,m) ifelse(y>=2000 & m %in% 1:12,12*y+m,NA)
describe <- function(x) print(c(n=sum(is.finite(x)),quantile(x,c(.25,.5,.75),na.rm=TRUE)))
cm <- cm[match(z$ID[z$r4dyslipe %in% 0:1],cm$ID),]
describe(with(cm,monthnum(r4iwy,r4iwm)-monthnum(r3iwy,r3iwm)))
em <- merge(subset(m,r7hchole %in% 0:1),history,by="idauniq")
describe(with(em,monthnum(r7iwy,r7iwm)-monthnum(r6iwy,r6iwm)))
describe(with(em,monthnum(r7iwy,r7iwm)-monthnum(r6iwnrsy,r6iwnrsm)))
revised <- b[pos & b$r4hcholf %in% 6,]
flagcols <- paste0("r",5:10,"hcholf")
flagcols <- intersect(c(flagcols,"r11hcholf"),names(revised))
first <- apply(as.matrix(revised[,flagcols]),1,function(row){hits<-which(row==3); if(length(hits)) as.integer(sub("r([0-9]+)hcholf","\\1",names(row)[hits[1]])) else NA_integer_})
print(table(first,useNA="ifany"))
for(wave in unique(na.omit(first))){
 file <- list.files(Sys.getenv("ELSA_DIR"),pattern=paste0("^wave_",wave,"_elsa_data_eul.*\\.dta$"),recursive=TRUE,full.names=TRUE)[1]
 tmp<-tempfile(fileext=".dta");stopifnot(file.copy(file,tmp))
 item<-if(wave>=10) "henvrhc" else "hedacch"
 raw<-read_dta(tmp,col_select=all_of(c("idauniq",item)));unlink(tmp)
 resp<-raw[[item]][match(revised$idauniq[which(first==wave)],raw$idauniq)]
 stopifnot(all(resp %in% (if(wave>=10) 2:4 else 2)))
}
