lagv <- function(x,k) c(rep(NA_real_,k),head(x,-k))
rolling_z <- function(x,w=252,minobs=126) { out<-rep(NA_real_,length(x)); for(i in seq_along(x)){y<-x[max(1,i-w+1):i];y<-y[is.finite(y)];if(length(y)>=minobs&&sd(y)>0) out[i]<-(x[i]-mean(y))/sd(y)};out }
make_credit_features <- function(credit) {
  x <- credit[order(credit$Date),]
  x$HY_IG_OAS <- x$HY_OAS-x$IG_OAS
  x$HY_Change21 <- x$HY_OAS-lagv(x$HY_OAS,21)
  x$IG_Change21 <- x$IG_OAS-lagv(x$IG_OAS,21)
  x$HY_ValueZ <- rolling_z(x$HY_OAS)
  x$HY_IG_Z <- rolling_z(x$HY_IG_OAS)
  x$HY_ImprovementZ <- -rolling_z(x$HY_Change21)
  x
}
