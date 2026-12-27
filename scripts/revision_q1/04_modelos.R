Sys.setenv(TZ="America/Guayaquil")
source("scripts/revision_q1/01_reproducir.R")
out <- "productos/revision_q1/"
a <- readRDS("bases_limpias/COHORTE_PSICOPROFILAXIS_2018_2023.rds")
stopifnot(all(d$ROW_ID==seq_len(nrow(a))),all(d$PSICO==a$PSICO_VALIDADA))
z <- sapply(a[c(12,14,65,67)],function(x)toupper(gsub("[^A-Za-z0-9]","",x)))
z[is.na(z)] <- ""
has <- function(p)rowSums(matrix(grepl(p,z),nrow(z)))>0
na <- "[NO DISPONIBLE]"
label <- function(x)ifelse(is.na(x),na,as.character(x))
d$year <- label(d$ANIO)
d$week <- label(d$EG_SEM)
d$ctrl <- label(cut(d$CONTROLES,c(-Inf,0,4,7,Inf),labels=c("0","1-4","5-7","8+")))
base <- s$AJUSTE$P2
other <- s$AJUSTE$OTROS
# DR marginal y gradiente analítico sobre la misma distribución de covariables
fit <- function(id,sel,adj=base,y="CESAREA",expvar="PSICO",spline=FALSE){
 x <- d[which(sel & complete.cases(d[c(y,expvar,vars_de(adj))])),]
 obj <- aplicar_regla10(x,y,adj)
 x <- obj$df
 lev <- levels(x[[expvar]])
 if(spline){
 x$SES6 <- pmin(x$SESIONES,6)
 knots <- Hmisc::rcspline.eval(x$SES6,nk=3,knots.only=TRUE)
 term <- paste0("rcs(SES6,c(",paste(knots,collapse=","),"))")
 }else term <- expvar
 f <- as.formula(paste(y,"~",term,"+",rhs_set(x,adj)))
 m <- glm(f,data=x,family=poisson("log"),x=T)
 b <- coef(m)
 stopifnot(!anyNA(b),m$converged)
 V <- sandwich::vcovHC(m,type="HC0")
 ix <- which(attr(m$x,"assign")==1)
 mat <- if(spline) Hmisc::rcspline.eval(0:6,knots=knots,inclx=T) else contrasts(x[[expvar]])
 risk <- function(i){
 X <- m$x
 X[,ix] <- rep(mat[i,],each=nrow(X))
 mu <- drop(exp(X%*%b))
 list(avg=mean(mu),grad=colMeans(X*mu))
 }
 ref <- risk(1)
 se <- function(g)sqrt(drop(g%*%V%*%g))
 bind_rows(lapply(2:length(lev),function(i){
 g <- numeric(length(b));g[ix] <- mat[i,]-mat[1,]
 rr <- exp(sum(g*b)+c(0,-1,1)*1.96*se(g))
 alt <- risk(i)
 dr <- 100*(alt$avg-ref$avg+c(0,-1,1)*1.96*se(alt$grad-ref$grad))
 v <- x[[expvar]]
 n <- function(j)sum(v==lev[j])
 ev <- function(j)sum(x[[y]][v==lev[j]])
 data.frame(id,y,grupo=lev[i],ref=lev[1],N=nrow(x),eventos=sum(x[[y]]),N_grupo=n(i),ev_grupo=ev(i),N_ref=n(1),ev_ref=ev(1),
 RRa=rr[1],LI=rr[2],LS=rr[3],DR_pp=dr[1],DR_LI=dr[2],DR_LS=dr[3],riesgo_ref=ref$avg,riesgo_grupo=alt$avg,
 ajuste=paste(deparse(f),collapse=" "),fusion=obj$log,pred_gt1=sum(fitted(m)>1))
 }))
}
principal <- fit("Principal",d$P2)
stopifnot(abs(principal$RRa-r$RP_aj)<1e-9)
classify <- function(x){
 use <- grepl("^(A3|B2|C1|D1|D2|E3)",x$id)
 q <- round(x$RRa,2)
 x$clasificacion <- ifelse(use,ifelse(q<=.92,"Se mantiene",ifelse(q<1,"Se debilita","Desaparece o se invierte")),"—")
 x$impreciso <- x$LS/x$LI>=1.5 | (startsWith(x$id,"C1") & x$ev_ref<100)
 x$clasificacion[x$impreciso] <- paste(x$clasificacion[x$impreciso],"· impreciso")
 x$clasificacion[x$clasificacion=="— · impreciso"] <- "Impreciso"
 x$cambio_086 <- ifelse(x$y=="CESAREA",x$RRa-.86,NA)
 x
}
