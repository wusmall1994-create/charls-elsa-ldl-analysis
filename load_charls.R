library(haven)
root <- Sys.getenv("CHARLS_DIR")
stopifnot(dir.exists(root))
readmod <- function(path, cols) { tmp <- tempfile(fileext=".dta"); on.exit(unlink(tmp)); stopifnot(file.copy(file.path(root,path),tmp)); read_dta(tmp,col_select=all_of(cols)) }
h <- readmod("Harmonized CHARLS/H_CHARLS_D_Data/H_CHARLS_D_Data.dta",c("ID_w1","ID","r1agey","r1dyslipe","r3dyslipe","inw3","r2dyslipe","r4dyslipe","r1doctor1m","r2doctor1m","r3doctor1m","r2hosp1y","r3hosp1y","r3rxdyslip","h1rural","raeducl","ragender"))
a <- readmod("2011/Blood_20140429/Blood_20140429.dta",c("ID","newldl","newcho","newhdl"))
b <- readmod("2015/Blood/Blood.dta",c("ID","bl_ldl","bl_cho","bl_hdl"))
stopifnot(!anyDuplicated(a$ID),!anyDuplicated(b$ID),!anyDuplicated(h$ID),!anyDuplicated(na.omit(h$ID_w1[h$ID_w1!=""])))
h$x <- a$newldl[match(h$ID_w1,a$ID)]
h$y <- b$bl_ldl[match(h$ID,b$ID)]
h$n1 <- (a$newcho-a$newhdl)[match(h$ID_w1,a$ID)]
h$n3 <- (b$bl_cho-b$bl_hdl)[match(h$ID,b$ID)]
cut <- 4.1*38.67
nhcut <- 4.9*38.67
