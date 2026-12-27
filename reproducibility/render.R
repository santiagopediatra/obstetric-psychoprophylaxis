# Rebuild the approved figures from disclosure-reviewed aggregate inputs.
library(grid)
library(dagitty)
out <- 'build/'
dir.create(out,showWarnings=FALSE)
csv <- function(f)read.csv(paste0('results/tables/',f,'.csv'),fileEncoding='UTF-8-BOM')
flow <- read.csv2('results/tables/07_figura1_conteos.csv')
d <- csv('Detalle')
w <- csv('Wald')
dag <- lapply(c('A','B'),function(i)dagitty(paste(readLines(paste0('documentation/DAG_',i,'.txt')),collapse='\n')))
hist0 <- csv("04_dosis_histograma")
tip <- csv("09_figure3_tipping_EN")
ref <- csv("05_tipping")
th <- csv("05_tipping_umbral")
pp <- csv("12_ppc_bernoulli")
stopifnot(all(vapply(dag,isAcyclic,logical(1))),!"Mode"%in%names(dag[[1]]),"Mode"%in%names(dag[[2]]))
audit <- list()
check <- function(fig,item,orig,value,source,label=value){
 ok <- if(is.numeric(orig))abs(orig-value)<1e-10 else orig==value
 stopifnot(all(ok))
 audit[[length(audit)+1]] <<- data.frame(Figure=fig,Item=item,Source=source,Original=as.character(orig),Used=as.character(value),Display=as.character(label),Match=ok)
}
num <- function(x) formatC(x,format="d",big.mark=",")
pct <- function(x)ifelse(x<.05,"<0.1%",sprintf("%.1f%%",x))
flow$fmt <- num(flow$n)
flow$prop <- pct(flow$percentage)
check("1",paste(flow$population,flow$item),flow$n,as.numeric(gsub(",","",flow$fmt)),"07_figura1_conteos.csv",flow$fmt)
i <- which(flow$type=="Exposure")
check("1",paste(flow$population[i],flow$item[i],"%"),flow$percentage[i],100*flow$n[i]/flow$denominator[i],"07_figura1_conteos.csv",flow$prop[i])
titles <- c("A. Cesarean delivery","B. Episiotomy","C. Postpartum hemorrhage","D. Early skin-to-skin contact")
pl <- ifelse(w$p<.001,"p < 0.001",sprintf("p = %.3f",w$p))
stopifnot(identical(pl,c("p < 0.001","p = 0.019","p = 0.038","p = 0.001")))
for(k in 1:4){
 a <- d[d$desenlace==w$desenlace[k],]
 stopifnot(identical(a$sesiones,c(0:5,"≥6")))
 h <- subset(hist0,Desenlace==w$desenlace[k])
 check("2",paste(titles[k],"n",a$sesiones),h$n[match(0:6,h$SESIONES)],a$N,"04_dosis_histograma.csv vs Detalle",num(a$N))
 check("2",paste(titles[k],"N"),w$N[k],sum(a$N),"Wald vs Detalle",num(w$N[k]))
 check("2",paste(titles[k],"global p"),csv("Wald")$p[k],w$p[k],"Wald",pl[k])
 for(v in c("RRa","LI","LS")){
 j <- which(d$desenlace==w$desenlace[k]&!is.na(d[[v]]))
 check("2",paste(titles[k],v,d$sesiones[j]),csv("Detalle")[[v]][j],d[[v]][j],"Detalle")
 }
}
stopifnot(nrow(tip)==801)
ref$Delta <- ref$Delta*100
for(i in 1:4)check("3",paste(names(tip)[c(1,5:7)[i]],tip$delta_pp),ref[[c(4,9:11)[i]]],tip[[c(1,5:7)[i]]],"05_tipping.csv vs 09_figure3_tipping_EN.csv")
cuts <- c(-20,-9.4)
check("3",c("RR threshold","CI threshold"),100*c(th$Delta_RP_cruza_1[1],th$Delta_IC_incluye_1[1]),cuts,"05_tipping_umbral.csv",c("−20.0 pp","−9.4 pp"))
metric <- function(s)as.numeric(pp$value[pp$metric==s & pp$section=="Bernoulli PPC"])
obs <- metric("observed_proportion")
nr <- as.numeric(pp$value[pp$metric=="replicates"&pp$section=="Bernoulli PPC settings"])
bins <- csv("PPC_bins")
panel <- bins$panel
check("S2",paste("Panel",1:2,"replicates"),rep(nr,2),as.numeric(tapply(bins$n,panel,sum)),"12_ppc_bernoulli.csv vs SVG")
check("S2",paste("Panel",1:2,"observed proportion"),metric("observed_events")/metric("n"),obs,"12_ppc_bernoulli.csv")
ink <- "#142F45"; blue <- "#005B85"; rust <- "#A84609"; gray <- "#526778"; pale <- "#DDE6EB"
mm <- function(x)unit(x,"mm")
Y <- function(y)mm(H-y)
txt <- function(x,y,s,size=9,b=FALSE,col=ink,align="center",rot=0){
 stopifnot(size>=8)
 grid.text(s,mm(x),Y(y),just=c(align,"center"),rot=rot,gp=gpar(fontfamily="Liberation Sans",fontface=if(b)2 else 1,fontsize=size,col=col,lineheight=1.02))
}
line <- function(x,y,col=gray,lwd=.85,lt=1,head=F){
 grid.lines(mm(x),Y(y),gp=gpar(col=col,fill=col,lwd=lwd,lty=lt,lineend="butt"),arrow=if(head)arrow(length=mm(1.5),type="closed",angle=22))
}
rect <- function(x,y,w,h,bg,edge=NA)grid.rect(mm(x),Y(y),mm(w),mm(h),gp=gpar(fill=bg,col=edge,lwd=.8))
draw <- function(id,h,fun){
 H <<- h
 for(ext in c("pdf","tiff")){
 file <- paste0(out,"Figure",id,".",ext)
 if(ext=="pdf")Cairo::CairoPDF(file,width=180/25.4,height=h/25.4,bg="white") else tiff(file,width=round(180*600/25.4),height=round(h*600/25.4),units="px",res=600,type="cairo",compression="lzw",bg="white")
 grid.newpage();fun();dev.off()
 }
}
fig1 <- function(){
 box <- function(x,y,h,title,body,bg="#EEF5F9",width=56){
 rect(x,y,width,h,bg,gray)
 lines <- c(strsplit(title,"\n")[[1]],body)
 nb <- length(lines)-length(body)
 for(i in seq_along(lines)){
 label <- lines[i]
 txt(x,y+3.65*(i-(length(lines)+1)/2)+if(i<=nb)-.35 else .35,label,if(i<=nb)8.7 else 8.4,i<=nb,if(i<=nb)blue else ink)
 }
 }
 pop <- function(i,x,y,h,title,extra=NULL){
 v <- flow[flow$population==unique(flow$population)[i]&flow$type%in%c("Population","Exposure"),]
 box(x,y,h,title,c(paste("N =",v$fmt[1]),"No recorded psychoprophylaxis",paste0("(0 sessions): ",v$fmt[2]," (",v$prop[2],")"),"Recorded psychoprophylaxis",paste0("(≥1 session): ",v$fmt[3]," (",v$prop[3],")"),if(i==1)paste0("Missing exposure: ",v$fmt[4]," (",v$prop[4],")"),extra),if(i==5)"#D9EDEB" else "#EEF5F9")
 }
 ex <- flow$fmt[flow$type=="Exclusion"]
 exc <- function(x,y,key,lab) box(x,y,15,"Excluded",paste0(lab,": ",ex[key]),"white")
 ar <- function(x,y,z)line(c(x,x),c(y,z),head=T)
 for(v in list(c(31,37),c(64,70),c(97,103))){
 ar(90,v[1],v[2]);line(c(90,122),rep(mean(v),2),head=T)
 }
 pop(1,90,16,30,"Master obstetric dataset")
 exc(150,34,1:2,c("Abortion or uterine curettage","Missing exposure data"))
 pop(2,90,50.5,27,"P0 · Initial cohort of\nobstetric events")
 exc(150,67,3:4,c("Multifetal gestation","Missing plurality data"))
 pop(3,90,83.5,27,"P1 · Singleton pregnancies")
 exc(150,100,5:6,c("Missing gestational age","Preterm delivery"))
 pop(4,90,122,38,"P1T · Term singleton pregnancies\n(≥37 weeks)",c("Postpartum hemorrhage, labor","companion, maternal ICU admission"))
 line(c(90,90),c(141,144));line(c(30,150),c(144,144))
 for(x in c(30,90,150)){ar(x,144,147);ar(x,162,166);ar(x,198,202)}
 box(30,154.5,15,"Excluded",c("Recorded previous cesarean",paste0("delivery: ",ex[7])),"white")
 exc(90,154.5,8:9,c("Cesarean delivery","Missing delivery mode"))
 exc(150,154.5,10:11,c("Stillbirth","Missing vital status at birth"))
 pop(5,30,182,32,"P2 · Term singleton pregnancies\nwithout recorded previous\ncesarean delivery")
 pop(6,90,182,32,"PV · Vaginal deliveries in P1T")
 pop(7,150,182,32,"PN · Live births in P1T")
 m <- flow$fmt[flow$type=="Model"]
 box(30,211,18,"Main model for cesarean delivery",c(paste(m[1],"complete cases"),paste(m[2],"excluded for incomplete data")))
 ar(30,220,224)
 box(30,229.5,11,"Primary outcome","Cesarean delivery","#D9EDEB")
 box(90,214.5,25,"Vaginal delivery outcomes",c("Episiotomy","Third- or fourth-degree perineal","tear (OASIS, exploratory)","Any perineal tear","Non-supine position"))
 box(150,211,18,"Neonatal outcomes",c("Early skin-to-skin contact and","other neonatal outcomes"))
}
fig2 <- function(){
 ticks <- list(seq(.7,1.1,.1),seq(.7,1.4,.1),seq(.9,1.4,.1),seq(1,1.05,.01))
 lim <- list(c(.63,1.12),c(.68,1.45),c(.84,1.44),c(.99,1.055))
 for(k in 1:4){
 dx <- ((k-1)%%2)*90; dy <- ((k-1)%/%2)*79
 a <- d[d$desenlace==w$desenlace[k],]
 x <- dx+seq(20,84,length.out=7)
 ym <- function(v)dy+61-46*(log(v)-log(lim[[k]][1]))/diff(log(lim[[k]]))
 txt(dx+3,dy+4,titles[k],10,T,ink,"left")
 txt(dx+3,dy+10,paste0("N = ",num(w$N[k]),"     Global ",pl[k]),9,F,ink,"left")
 txt(dx+3,dy+38,"Adjusted RR (95% CI)",8.6,rot=90)
 for(v in ticks[[k]]){
 line(dx+c(15,89),rep(ym(v),2),pale,.65)
 txt(dx+13.8,ym(v),sprintf("%.2f",v),8.2,align="right")
 }
 line(dx+c(15,89),rep(ym(1),2),gray,1,2)
 for(i in 2:7){
 line(rep(x[i],2),ym(c(a$LI[i],a$LS[i])),ink,1.3)
 for(v in c(a$LI[i],a$LS[i]))line(x[i]+c(-1.15,1.15),rep(ym(v),2),ink,1.3)
 grid.circle(mm(x[i]),Y(ym(a$RRa[i])),mm(1.08),gp=gpar(col=ink,fill=ink))
 }
 grid.polygon(mm(x[1]+c(-1.4,0,1.4,0)),Y(ym(1)+c(0,1.4,0,-1.4)),gp=gpar(col=ink,fill="white",lwd=1.25))
 line(dx+c(15,89),rep(dy+61,2))
 txt(x,dy+64,a$sesiones,8.6,T)
 txt(x,dy+68.4,num(a$N),8.1)
 txt(dx+12,dy+68.4,"n",8.2,T)
 txt(dx+52,dy+74,"Number of recorded sessions",8.8)
 }
}
fig3 <- function(){
 xx <- function(x)18+(x+40)*1.96
 yy <- function(y)98-(y-.5)*99
 for(v in seq(.6,1.3,.1)){
 line(c(18,174.8),rep(yy(v),2),pale,.65)
 txt(15.5,yy(v),sprintf("%.1f",v),8.8,align="right")
 }
 x <- xx(tip$delta_pp)
 grid.polygon(mm(c(x,rev(x))),Y(yy(c(tip$ci95_lower_corrected,rev(tip$ci95_upper_corrected)))),gp=gpar(fill="#CFE5F1",col=NA))
 line(range(x),rep(yy(1),2),ink,1.1,2)
 line(range(x),rep(yy(tip$adjusted_pr_corrected[tip$delta_pp==0]),2),gray,1,3)
 for(i in 1:2){
 x0 <- xx(cuts[i]);y0 <- c(6,14)[i]
 line(c(x0,x0),c(y0,98),rust,1.15)
 txt(x0+2,y0,c("Δ = −20.0 pp: corrected RR reaches 1","Δ = −9.4 pp: 95% CI includes 1")[i],9.1,T,rust,"left")
 }
 line(x,yy(tip$adjusted_pr_corrected),blue,2.1)
 line(range(x),c(98,98))
 v <- seq(-40,40,10)
 txt(xx(v),102,gsub("-","−",ifelse(v==0,"0",sprintf("%+d",v))),8.6)
 txt(96,111,"Hypothetical difference in nulliparity prevalence, exposed minus unexposed\n(percentage points)",9.4)
 txt(5,55,"Adjusted RR corrected for unmeasured confounding",9.4,rot=90)
}
figS2 <- function(){
 xx <- function(v)20+(v-15.5)*17.2
 for(i in 1:2){
 dy <- (i-1)*54
 yy <- function(y)dy+51-y*.177
 txt(20,dy+4,unique(pp$group[pp$section=="Bernoulli PPC"])[i],10,T,ink,"left")
 for(v in seq(0,200,50)){
 line(c(20,174.8),rep(yy(v),2),pale)
 txt(18,yy(v),v,8.7,align="right")
 }
 a <- subset(bins,panel==i)
 rect(xx(a$lo+.125),yy(a$n/2),.25*17.2,.177*a$n,"#61A6C9")
 line(c(20,174.8),rep(yy(0),2))
 line(rep(xx(obs[i]*100),2),yy(c(0,235)),rust,2.1)
 }
 txt(xx(16:24),109,16:24,9)
 txt(96,116,"Proportion of cesarean deliveries (%)",9.5)
 txt(4,55,"Posterior predictive replicates",9.5,rot=90)
 rect(65,124,6,3.5,"#61A6C9");txt(70,124,"Replicated",9,align="left")
 line(c(98,104),c(124,124),rust,2.1);txt(106,124,"Observed",9,align="left")
}
# Single inventory of the edges actually rendered, with explicit port positions in mm.
graphPanel <- function(k,render=TRUE){
 A <- k==1; dy <- (k-1)*128
 nodes <- list(); links <- character()
 node <- function(id,x,y,width,height,label,kind="base"){
 nodes[[id]] <<- list(x=x,y=y,w=width,h=height,label=label,kind=kind)
 }
 node("X",20,64,35,25,"Exposure\nPsychoprophylaxis","focus")
 node("Y",158,64,33,25,if(A)"Outcome\nCesarean delivery" else "Outcome\nEpisiotomy","focus")
 middle <- c(MaternalAge="Maternal age",Parity="Parity",PriorCesarean="Recorded previous\ncesarean delivery",Year="Year of delivery",Care="Intrapartum care (companion,\nposition, anesthesia)",MaritalStatus="Marital status",EthnicGroup="Cultural group",EducationalLevel="Educational level",HealthInsurance="Health insurance",Motivation="Maternal motivation",Comorbidity="Comorbidity")
 for(i in seq_along(middle)){
 id <- names(middle)[i]
 kind <- if(id%in%latents(dag[[k]]))"latent" else if(id%in%adjustedNodes(dag[[k]]))"selected" else if(id=="Care")"care" else "base"
 node(id,90,c(23,32,42,53,65,76,85,94,103,112,121)[i],if(i==5)44 else 36,if(i%in%c(3,5))9 else 6.2,middle[i],kind)
 }
 node("Timing",120,10,29,9,"Timing of delivery","prior")
 node("GA",158,10,36,12,"Gestational age\nat delivery ≥37 weeks","selected")
 if(!A)node("Mode",52,10,28,9,"Mode of delivery","selected")
 node("Visits",41,112,25,11,"Number of\nprenatal visits","prior")
 node("Risk",14,112,25,11,"Obstetric risk\nat admission","care")
 port <- function(id,side,z=0){
 v <- nodes[[id]]
 switch(side,L=c(v$x-v$w/2,v$y+z),R=c(v$x+v$w/2,v$y+z),U=c(v$x+z,v$y-v$h/2),D=c(v$x+z,v$y+v$h/2))
 }
 edge <- function(a,b,start,end,p=0,r=0,via=NULL,color=gray){
 links <<- c(links,paste(a,b,sep=" -> "))
 xy <- rbind(port(a,start,p),if(length(via))matrix(via,ncol=2,byrow=T),port(b,end,r))
 if(render)line(xy[,1],xy[,2]+dy,color,.83,1,T)
 }
 if(render)txt(2,dy+4,if(A)"A. Cesarean delivery" else "B. Episiotomy",10,T,ink,"left")
 for(i in setdiff(seq_along(middle),5)){
 id <- names(middle)[i]
 edge(id,"X","L","R",0,(i-6)*2.12)
 edge(id,"Y","R","L",0,(i-6)*2.12)
 }
 edge("MaternalAge","Parity","D","U")
 edge("Parity","PriorCesarean","D","U")
 edge("EthnicGroup","EducationalLevel","D","U")
 edge("EducationalLevel","HealthInsurance","D","U")
 edge("Motivation","Visits","L","R")
 edge("Comorbidity","Visits","L","R",0,3)
 edge("Comorbidity","Risk","L","D",1,0,c(60,122,14,122))
 edge("Visits","X","U","D",0,9)
 edge("X","Risk","D","U",-5,0)
 edge("X","Care","R","L",.8,0,color=blue)
 edge("Care","Y","R","L",0,.8,color=blue)
 edge("Timing","GA","R","L")
 edge("MaternalAge","Timing","R","D",-1,-6)
 edge("Parity","Timing","R","D",-1,0)
 edge("Comorbidity","Timing","R","D",1,11,c(177.5,122,177.5,20,136,20))
 edge("X","Y","R","L",-3.9,-3.9,c(66,58.3,114,58.3),blue)
 edge("Risk","Y","D","D",-6,0,c(8,126.6,158,126.6))
 if(A){
 edge("X","Timing","U","L",0,0,c(20,10))
 edge("Y","Timing","U","D",0,6)
 }else{
 edge("X","Mode","U","L",0,0,c(20,10))
 edge("X","Timing","U","U",-7,0,c(13,7,36,7,40,2,120,2))
 edge("MaternalAge","Mode","L","D",-1,5)
 edge("Parity","Mode","L","D",-1,0)
 edge("PriorCesarean","Mode","L","D",-2,-6)
 edge("PriorCesarean","Timing","R","D",-2,5)
 edge("Mode","Timing","R","L")
 edge("Mode","Y","R","U",3,5,c(86,17,141,17))
 edge("Timing","Y","D","U",8,-6)
 }
 if(render)for(v in nodes){
 col <- switch(v$kind,focus=blue,selected=rust,base="#236B67",gray)
 bg <- switch(v$kind,focus=blue,selected="#FFF0DE",base="#E7F4F1",care="#E2EFF9",latent="#F4F5F6","white")
 grid.rect(mm(v$x),Y(v$y+dy),mm(v$w),mm(v$h),gp=gpar(fill=bg,col=col,lwd=.9,lty=if(v$kind=="latent")2 else 1))
 txt(v$x,v$y+dy,v$label,8.25,v$kind=="focus",if(v$kind=="focus")"white" else ink)
 }
 E <- edges(dag[[k]])
 original <- paste(E$v,E$w,sep=" -> ")
 if(!setequal(original,links))print(list(setdiff(original,links),setdiff(links,original)))
 stopifnot(setequal(names(nodes),names(dag[[k]])),!anyDuplicated(links),setequal(original,links),length(original)==length(links))
 invisible(links)
}
graphPanel(1,F);graphPanel(2,F)
figS1 <- function(){graphPanel(1);graphPanel(2)}
draw("1",237,fig1)
draw("2",157,fig2)
draw("3",120,fig3)
draw("S1",256,figS1)
draw("S2",130,figS2)
