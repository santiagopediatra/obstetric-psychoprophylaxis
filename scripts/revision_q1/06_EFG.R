tabs$Riesgo <- bind_rows(lapply(c(9,10,69,70),function(i){
 val <- label(a[[i]])
 miss <- val%in%c(na,"#REF!","S/D","SIN DATOS") | (i%in%c(9,69)&val=="0")
 pop(function(x){
 j <- x$ROW_ID
 bind_rows(lapply(c("SI","NO","Total"),function(g){
 k <- j[x$PSICO==g|g=="Total"]
 data.frame(campo=names(a)[i],momento=na,PSICO=g,valor=sort(unique(val)),n=as.integer(table(factor(val[k],levels=sort(unique(val))))),N=length(k),pct_falta=100*mean(miss[k])) |> mutate(pct=100*n/N)
 }))
 })
}))
prev <- function(flags,annual=F){
 bind_rows(lapply(c("P1T","P2"),function(p)bind_rows(lapply(c("Total",if(annual)c(2018:2023,na)),function(t)bind_rows(lapply(c("SI","NO"),function(g){
 w <- which(d[[p]]&(t=="Total"|d$year==t)&d$PSICO==g)
 data.frame(poblacion=p,year=t,PSICO=g,codigo=names(flags),N=length(w),n=unname(sapply(flags,function(f)sum(f[w])))) |> mutate(pct=100*n/N)
 }))))))
}
zz <- c("Z340","Z354","Z356","Z641")
tabs$Rastro <- prev(setNames(lapply(zz,function(i)has(paste0("^",i,"$"))),zz),T)
# E2. Parámetros del análisis original y contraste externo comunicado
vg <- read.csv("parametros/vogel2015_robson.csv")
rate <- function(i)weighted.mean(vg$cesarea_pct[i],vg$tamano_pct[i])
u <- rate(1:2)/rate(3:4)
pbar <- sum(vg$tamano_pct[1:2])/sum(vg$tamano_pct)
w <- r$N_si/r$N
correct <- function(x) x |> mutate(delta_pp=100*(p1-p0),B=(1+p1*(RR_UY-1))/(1+p0*(RR_UY-1)),RR_corr=r$RP_aj/B,LI=r$RP_aj_li/B,LS=r$RP_aj_ls/B)
grid <- expand.grid(global=c(.4,.5,.53,.6,pbar),RR_UY=c(1.5,2,2.45,3,u))
tabs$E2_umbral <- bind_rows(lapply(c("LI","RRa","LS"),function(l){
 b <- switch(l,LI=r$RP_aj_li,RRa=r$RP_aj,LS=r$RP_aj_ls)
 grid |> mutate(limite=l,delta_pp=100*(b-1)*(1+global*(RR_UY-1))/((RR_UY-1)*(1-w+b*w)),p0=global-w*delta_pp/100,p1=p0+delta_pp/100,factible=p0>=0&p0<=1&p1>=0&p1<=1)
}))
tabs$E2 <- correct(expand.grid(grid_id=seq_len(nrow(grid)),delta=(-100:100)/100) |> mutate(global=grid$global[grid_id],RR_UY=grid$RR_UY[grid_id],p0=global-w*delta,p1=p0+delta) |> filter(p0>=0,p0<=1,p1>=0,p1<=1))
tabs$Quito <- correct(data.frame(escenario="Externo Tello 2025 · primíparas",RR_UY=unique(grid$RR_UY),p1=.625,p0=.444))
d$previa <- as.integer(has("^O10|^O24[0-3]$"))
d$gest <- as.integer(has("^O1[345]|^O244$"))
d$present <- as.integer(has("^O32"))
d$O99 <- as.integer(has("^O99"))
root <- c("O10","O24","O99","O13","O14","O15","O32")
exact <- sort(unique(c(z[substr(z,1,3)%in%root],paste0("O24",0:4))))
flags <- c(setNames(lapply(root,function(i)has(paste0("^",i))),paste(root,"familia")),setNames(lapply(exact,function(i)has(paste0("^",i,"$"))),exact),list(Previa=d$previa,Gestacional=d$gest,Presentacion=d$present))
tabs$Prevalencias <- prev(flags)
models <- function(prefix,sel,y,adj){
 m1 <- c(adj,"previa");m2 <- c(m1,"gest","present")
 bind_rows(if(prefix=="E4")fit("E4 basal",sel,adj,y),fit(paste(prefix,"M1"),sel,m1,y),fit(paste(prefix,"M2"),sel,m2,y),
 fit(paste(prefix,"M1 + O99"),sel,c(m1,"O99"),y),fit(paste(prefix,"M2 + O99"),sel,c(m2,"O99"),y))
}
tabs$E3 <- models("E3",d$P2,"CESAREA",base)
tabs$E4 <- models("E4",d$P1T,"UCI_MATERNA",other)
x <- has("^O820$");y <- has("^O821$")
d$tipo <- ifelse(x&y,"Ambos",ifelse(x,"O820",ifelse(y,"O821","Sin clasificar")))
tabs$F <- bind_rows(lapply(c("Total",2018:2023,na),function(t)bind_rows(lapply(c("SI","NO","Total"),function(g){
 i <- which(d$P2&(t=="Total"|d$year==t)&(g=="Total"|d$PSICO==g))
 j <- i[which(d$CESAREA[i]==1)]
 cat <- c("O820","O821","Ambos","Sin clasificar")
 data.frame(year=t,PSICO=g,tipo=c(cat,"Total cesáreas"),N_P2=length(i),cesareas=length(j),n=c(as.integer(table(factor(d$tipo[j],levels=cat))),length(j))) |> mutate(pct_ces=100*n/cesareas,pct_P2=100*n/N_P2)
}))))
tabs$G <- bind_rows(fit("G vaginal",d$PV,other,"HEMORRAGIA"),fit("G cesárea",d$P1T&d$CESAREA==1,other,"HEMORRAGIA"))
tabs$G_crudo <- d |> filter(P1T) |> group_by(CESAREA,PSICO) |> summarise(total=n(),N=sum(!is.na(HEMORRAGIA)),eventos=sum(HEMORRAGIA,na.rm=T),pct=100*eventos/N,faltan=total-N,.groups="drop")
saveRDS(tabs,paste0(out,"AG.rds"))
