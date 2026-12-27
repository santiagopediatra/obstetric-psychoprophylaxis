# Desde la raíz: Rscript --vanilla productos/revision_q1/10_final.R
source("scripts/revision_q1/04_modelos.R")
library(openxlsx)
d1 <- readRDS("bases_derivadas/AUDITORIA_DERIVADAS_FASE1.rds")
stopifnot(all(d1$ROW_ID==d$ROW_ID))
mad <- d1$FECHA_NAC_MADRE_PARSEADA
mad[is.na(d$EDAD_AL_PARTO)|d$EDAD_AL_PARTO<9] <- NA
part <- d$FECHA_PARTO
j <- which(d$P2 & !is.na(mad) & !is.na(part))
gid <- vctrs::vec_group_id(data.frame(mad=mad[j],part=part[j]))
gr <- Filter(function(i)length(i)>1,split(j,gid))
stopifnot(length(gr)==40,length(unlist(gr))==86)
vars <- data.frame(sexo=a$SEXO_RN1,peso=a$PESO_RN1_VALIDADO,EG=d$EG,via=d$TIPO_PARTO,instruccion=d$INSTRUCCION_ORIG,civil=d$ESTADO_CIVIL_ORIG)
vars$sexo[!vars$sexo%in%c("M","F","MASCULINO","FEMENINO")] <- NA
agree <- function(x)if(length(unique(na.omit(x)))>1)"D" else if(anyNA(x))"?" else "C"
groups <- bind_rows(lapply(gr,function(i){
 h <- i[1]
 data.frame(filas=length(i),frecuencia_materna=sum(mad[d$P2]==mad[h],na.rm=T),
 frecuencia_parto=sum(part[d$P2]==part[h],na.rm=T),patron_materno=format(mad[h],"%m%d")=="0101",
 patron_parto=format(part[h],"%m%d")=="0101",t(vapply(vars[i,],agree,"")),
 multiple=any(has("^O30|^O84")[i]),exposicion=agree(d$PSICO[i]),sesiones=agree(d$SESIONES[i]))
}))
groups$dia_mes_igual <- unname(sapply(gr,function(i)all(format(mad[i],"%m%d")==format(part[i],"%m%d"))))
groups$fecha_copiada <- unname(sapply(gr,function(i)all(a[[2]][i]==a[["FECHA NACIMIENTO"]][i])))
groups$lugar_materno <- unname(sapply(gr,function(i)agree(a[[3]][i])))
groups$clase <- with(groups,case_when(
 patron_materno | fecha_copiada | (filas>=3 & dia_mes_igual) ~ "Fecha por defecto (posible)",
 sexo=="C"&peso=="C" ~ "Posible duplicado",
 filas==2 & EG=="C" & via=="C" & instruccion=="C" & civil=="C" & peso=="D" ~ "Posible gemelar",
 TRUE ~ "Coincidencia"))
groups <- groups |> arrange(clase,desc(filas),sexo,peso,EG,via,instruccion,civil) |> relocate(clase)
rownames(groups) <- NULL
counts <- groups |> group_by(clase) |> summarise(grupos=n(),filas=sum(filas),.groups="drop")
print(counts)
print(colSums(groups[,7:12]=="C"))
dropall <- unlist(gr,use.names=F)
dropmore <- unlist(lapply(gr,function(i)i[-1]),use.names=F)
results <- bind_rows(principal,fit("Excluir los 40 grupos",d$P2 & !d$ROW_ID%in%dropall),
 fit("Primera fila por grupo",d$P2 & !d$ROW_ID%in%dropmore)) |>
 mutate(P2_antes_de_casos_completos=sum(d$P2)-c(0,length(dropall),length(dropmore))) |>
 select(id,P2_antes_de_casos_completos,N,eventos,RRa,LI,LS,N_grupo,ev_grupo,N_ref,ev_ref,ajuste,fusion)
print(results[,1:7])
# Prueba de Wald conjunta sobre los seis coeficientes respecto a cero sesiones
analyze <- function(k){
 e <- s$est[k,]; y <- e$var; adj <- s$AJUSTE[[e$ajuste]]
 x <- d[which(d[[e$pob]] & complete.cases(d[c(y,"SESIONES_CAT",vars_de(adj))])),]
 obj <- aplicar_regla10(x,y,adj)
 x <- obj$df
 f <- as.formula(paste(y,"~ SESIONES_CAT +",rhs_set(x,adj)))
 m <- glm(f,poisson(link="log"),data=x)
 ix <- grep("^SESIONES_CAT",names(coef(m)))
 stopifnot(m$converged,length(ix)==6,levels(x$SESIONES_CAT)[1]=="0",!anyNA(coef(m)))
 V <- sandwich::vcovHC(m,type="HC0")[ix,ix]
 b <- coef(m)[ix]; se <- sqrt(diag(V))
 W <- drop(crossprod(b,solve(V,b)))
 g <- x$SESIONES_CAT
 list(tab=data.frame(desenlace=e$Desenlace,poblacion=e$pob,sesiones=c(0:5,"≥6"),N=as.integer(table(g)),eventos=as.integer(tapply(x[[y]],g,sum)),RRa=c(1,exp(b)),LI=c(NA,exp(b-1.96*se)),LS=c(NA,exp(b+1.96*se))),
 test=data.frame(desenlace=e$Desenlace,poblacion=e$pob,N=nrow(x),eventos=sum(x[[y]]),Wald=W,gl=6,p=pchisq(W,6,lower.tail=FALSE),formula=paste(deparse(f),collapse=" "),fusion=obj$log))
}
models <- lapply(1:4,analyze)
est <- bind_rows(lapply(models,"[[","tab"))
wald <- bind_rows(lapply(models,"[[","test"))
print(wald[,1:7]);print(est)
b1 <- subset(read.xlsx(paste0(out,"RESULTADOS_REVISION.xlsx"),"B"),id=="B1")
stopifnot(all(wald$N==c(17612,15653,19675,20676)),max(abs(as.matrix(est[2:7,6:8])-as.matrix(b1[,11:13])))<1e-9)
notes <- c(
"Análisis post hoc. Se usaron las poblaciones originales. Las dos restricciones de grupos solo afectan las sensibilidades de cesárea.",
"Cada fila de Grupos representa un grupo sin identificador, ordenado por clasificación y perfil. Las dos fechas son iguales dentro del grupo. Hay 40 fechas maternas distintas y 40 fechas de parto distintas entre grupos.",
"Frecuencias individuales de cada fecha en P2 completa. El criterio de emparejamiento reproduce H3 con fecha materna parseada, edad calculada ≥9 y fecha derivada del parto disponible.",
"C indica concordancia completa, D dos o más valores observados distintos y ? información insuficiente. EG validada, vía detallada, sexo y peso del primer nacido, instrucción y estado civil originales normalizados.",
"Patrones materno y parto señalan el inicio del año natural. Fecha copiada indica igualdad literal del campo materno con el nacimiento neonatal. No se muestran fechas.",
"Prioridad 1. Posible fecha por defecto si hay patrón materno, fecha copiada o al menos tres filas con igual día y mes materno y del parto. El grupo de tres presenta copia literal. En el de siete solo coinciden día y mes. Ningún patrón demuestra el origen del registro.",
"Prioridad 2. Posible duplicado si coinciden sexo y peso además de ambas fechas. Evidencia débil por discordancia de EG, instrucción y exposición y vía incompleta.",
"Prioridad 3. Posible gemelar si dos filas coinciden en EG, vía, instrucción y estado civil con pesos diferentes. Difieren en sexo, lugar de nacimiento materno y sesiones. No hay corroboración por O30 u O84 (columna multiple).",
"Los demás grupos se clasifican como coincidencia. Las categorías son operativas, sin confirmación de identidad. Exposición y sesiones no deciden la clasificación.",
"Se retiene la primera fila según el orden inicial de la cohorte antes de filtrar casos completos. Es una decisión reproducible y arbitraria. No se eliminó ningún dato fuente. N_grupo corresponde a expuestas y N_ref a no expuestas.",
"Poisson log y HC0. Ajustes del proyecto, con spline de edad. Las sesiones son un factor de siete niveles, referencia cero. LI y LS son límites del IC 95 %. La referencia es fija y carece de IC.",
"Wald contrasta conjuntamente los seis coeficientes de sesiones frente a cero. Valores p sin corrección por multiplicidad. No es una prueba de tendencia. Escalas verticales diferentes por panel.",
"En hemorragia con ≥6 sesiones, el límite inferior sin redondear es ligeramente inferior a 1. El modelo categórico evalúa una hipótesis distinta a la del spline original.")
stopifnot(length(unique(mad[sapply(gr,min)]))==40,length(unique(part[sapply(gr,min)]))==40)
formatrr <- function(x)ifelse(is.na(x$LI),"1,000 (ref.)",chartr(".",",",sprintf("%.3f (%.3f–%.3f)",x$RRa,x$LI,x$LS)))
est$IC95 <- formatrr(est)
results$IC95 <- formatrr(results)
wide <- data.frame(Sesiones=est$sesiones[1:7])
for(n in wald$desenlace)wide[[n]] <- est$IC95[est$desenlace==n]
tabs <- list(Tabla=wide,Wald=wald,Detalle=est,Sensibilidad=results,Clasificacion=counts,Grupos=groups,Metodos=data.frame(Revision_post_hoc=notes))
wb <- createWorkbook()
for(n in names(tabs)){
 v <- tabs[[n]]
 addWorksheet(wb,n,gridLines=FALSE)
 writeDataTable(wb,n,v,tableStyle="TableStyleMedium2")
 freezePane(wb,n,firstActiveRow=2,firstActiveCol=if(n=="Metodos")1 else 2)
 w <- sapply(names(v),function(j)if(is.numeric(v[[j]]))max(nchar(j)+5,13) else max(nchar(j)+5,min(60,max(nchar(as.character(v[[j]])))+4)))
 setColWidths(wb,n,seq_along(v),if(n=="Metodos")110 else w)
 ix <- which(names(v)%in%c("formula","ajuste","fusion","Revision_post_hoc"))
 if(length(ix)){
 addStyle(wb,n,createStyle(wrapText=T,valign="center"),rows=2:(nrow(v)+1),cols=ix,gridExpand=T)
 setRowHeights(wb,n,2:(nrow(v)+1),65)
 }
 if(n=="Wald")addStyle(wb,n,createStyle(numFmt="0.00000E+00"),rows=2:5,cols=7)
}
file <- paste0(out,"Revision_final_post_hoc.xlsx")
saveWorkbook(wb,file,overwrite=T)
for(n in names(tabs)){
 v <- read.xlsx(file,n)
 stopifnot(nrow(v)==nrow(tabs[[n]]))
 for(j in which(sapply(tabs[[n]],is.numeric)))stopifnot(isTRUE(all.equal(v[[j]],tabs[[n]][[j]],tolerance=1e-10)))
}
library(patchwork)
figure <- function(en=FALSE){
 titles <- if(en)c("Cesarean delivery","Episiotomy","Postpartum hemorrhage","Early skin-to-skin contact") else wald$desenlace
 panels <- lapply(1:4,function(k){
 x <- est[est$desenlace==wald$desenlace[k],]
 x$sesiones <- factor(x$sesiones,levels=x$sesiones)
 color <- c("#00665F","#365593","#A33B25","#664591")[k]
 p <- if(wald$p[k]<.0001)"< 0.0001" else sprintf("= %.4f",wald$p[k])
 lab <- paste0(wald$poblacion[k],"   ·   N = ",format(wald$N[k],big.mark=if(en)"," else ".",decimal.mark=if(en)"." else ","),"   ·   ",if(en)"Overall Wald p " else "Wald global p ",if(en)p else chartr(".",",",p))
 ggplot(x,aes(sesiones,RRa))+
 geom_hline(yintercept=1,colour="#617182",linewidth=.45,linetype="dashed")+
 geom_errorbar(data=x[-1,],aes(ymin=LI,ymax=LS),width=.21,linewidth=.72,colour=color)+
 geom_point(data=x[-1,],size=3,colour=color)+
 geom_point(data=x[1,],shape=23,fill="white",stroke=1,size=3,colour="#33465A")+
 scale_x_discrete(limits=c(as.character(0:5),"≥6"),drop=FALSE)+
 scale_y_continuous(breaks=scales::breaks_pretty(5),labels=scales::label_number(accuracy=.01,decimal.mark=if(en)"." else ","),expand=expansion(mult=.12))+
 labs(title=paste0(LETTERS[k],".  ",titles[k]),subtitle=lab,x=NULL,y=if(k%%2)if(en)"Adjusted RR (95% CI)" else "RRa (IC 95 %)" else NULL)+
 theme_minimal(base_size=11)+theme(panel.grid.major.x=element_blank(),panel.grid.minor=element_blank(),panel.grid.major.y=element_line(colour="#E3E8ED"),
 plot.title=element_text(face="bold",colour=color,size=13),plot.subtitle=element_text(size=10,colour="#37485B"),axis.text=element_text(colour="#25384A"),plot.margin=margin(9,14,10,8))
 })
 wrap_plots(panels,ncol=2)+plot_annotation(
 title=if(en)"Figure 2. Outcomes by number of psychoprophylaxis sessions" else "Figura 2. Desenlaces según el número de sesiones de psicoprofilaxis",
 caption=if(en)"Sessions on the horizontal axis. Open diamonds mark the reference (0 sessions). Vertical scales differ by panel.\nPost hoc analysis. Poisson models with robust HC0 variance. Overall Wald tests with 6 degrees of freedom." else "Eje horizontal en sesiones. El rombo marca la referencia (0 sesiones). Las escalas verticales varían entre paneles.\nAnálisis post hoc. Modelos de Poisson con varianza robusta HC0. Pruebas globales de Wald con 6 grados de libertad.",
 theme=theme(plot.title=element_text(size=15,face="bold",colour="#172F46"),plot.caption=element_text(hjust=0,size=10,colour="#384E60",lineheight=1.2),plot.margin=margin(16,18,14,18)))
}
for(lang in c("ES","EN")){
 fig <- figure(lang=="EN")
 stem <- paste0(out,"Figura2_factor_",lang)
 for(ext in c("pdf","png","tiff")){
 args <- if(ext=="pdf")list(device=cairo_pdf) else if(ext=="tiff")list(compression="lzw") else list()
 do.call(ggsave,c(list(filename=paste0(stem,".",ext),plot=fig,width=10,height=7.6,dpi=if(ext=="png")180 else 600,bg="white"),args))
 }
}
writeLines(capture.output(sessionInfo()),paste0(out,"sessionInfo_final.txt"))
