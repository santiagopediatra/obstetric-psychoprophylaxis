library(openxlsx)
modelos <- c("A3","B","C1","D","E3","E4","G")
tabs[modelos] <- lapply(tabs[modelos],classify)
allm <- bind_rows(tabs[modelos])
fmt <- function(x)formatC(x,format="f",digits=2,decimal.mark=",")
summary_table <- function(x)data.frame(Analisis=ifelse(startsWith(x$id,"B"),paste(x$id,x$grupo,"vs 0"),x$id),N=x$N,Eventos=x$eventos,
 IC=paste0(fmt(x$RRa)," (",fmt(x$LI),"–",fmt(x$LS),")"),Clasificacion=x$clasificacion)
guide <- c(
"Revisión post hoc | HGDC 2018–2023. SI frente a NO salvo B. P0 es la cohorte, P1T los únicos ≥37 semanas, P2 excluye O34.2 u O75.7 de P1T.",
"En los modelos N y eventos son del ajuste completo. N_grupo y ev_grupo describen el nivel comparado, N_ref y ev_ref la referencia. En B se incluyen todos los niveles en un solo ajuste por modelo.",
"Poisson log HC0. LI y LS son límites del IC 95 %. DR en puntos porcentuales por estandarización marginal, IC por delta analítico. Riesgos en proporciones. pred_gt1 cuenta predicciones observadas superiores a 1.",
"Clasificación según RRa a dos decimales. ≤0,92 se mantiene, 0,93–0,99 se debilita, ≥1 desaparece o se invierte. Impreciso si LS/LI ≥1,5 (decisión operativa) o C1 con menos de 100 eventos de referencia. Cambio absoluto frente a 0,86.",
"A1 y A2 incluyen márgenes y cruces. Filtrar estrato antes de sumar. ctrl indica controles, week semanas completas, year año. A2 solo SI con cero controles. Origen por REFERIDO DE, agrupando textos raros o ambiguos. Los blancos estructurales no aplican.",
"A3 excluye 0 conserva cuatro casos completos con controles desconocidos. ≥1 exige dato conocido. B3 reproduce el spline de 3 nodos del proyecto. C conserva los valores registrados de 46 y 49 semanas, fuera del rango de plausibilidad del proyecto.",
"D1 usa P1T, sin y con ajuste por antecedente registrado. D2 excluye O34.2 y mantiene O75.7 aislado. D3 cuenta registros, incluidos los de vía desconocida. Códigos en cualquiera de los cuatro campos, sin puntos.",
"Riesgo conserva grafías y valores. Faltantes incluyen vacíos, marcadores y 0 en RIESGO. SCORE conserva 0 y el valor aislado 241 sin validar. Momento desconocido. Ninguno interviene en los ajustes.",
"Rastro contiene códigos exactos, sin crear paridad. E2 supone un confusor binario sin interacción. p1 y p0 son prevalencias hipotéticas en SI y NO. B=[1+p1(RR_UY−1)]/[1+p0(RR_UY−1)]. RR e IC corregidos dividen por B fijo.",
"E2 recorre diferencias factibles en ambos sentidos. E2_umbral resuelve cuándo cada extremo o el punto corregido llega a 1. global y RR_UY usan la cuadrícula original y los parámetros del proyecto (vogel2015_robson.csv).",
"Quito usa primíparas como escenario externo aportado, sin equipararlas a nulíparas observadas. Tello 2025, doi 10.1186/s12884-025-07651-8. Los intervalos condicionales no reflejan incertidumbre de los supuestos.",
"E3 en P2 y E4 en P1T (UCI como desenlace). M1 agrega un indicador de O10 u O24.0–3. M2 añade indicadores separados para O13–15 u O24.4 y para O32. + O99 agrega la familia por separado, sin asumir preexistencia. Prevalencias muestra familias y códigos exactos.",
"F usa P2 completa. O820 y O821 exclusivos. pct_ces sobre cesáreas, pct_P2 sobre toda P2 del estrato. G usa P1T por vía, ajusta también antecedente. G_crudo excluye faltantes solo del denominador de hemorragia. CESAREA 0 vaginal, 1 cesárea.",
"H1, S5 y S9 documentan resultados existentes de productos/csv. H2 compara el panel A original y el corregido con dagitty. Selección corresponde a GA y PriorCesarean. Latentes son paridad, motivación y comorbilidad.",
"H3 exige coincidencia exacta en campos completos por criterio. Madre indica fecha de nacimiento parseada con edad calculada ≥9, parto la fecha derivada, sexo y peso del primer RN. Fila completa compara también las ausencias. No se eliminó ningún registro.",
"[NO DISPONIBLE] indica dato ausente o porcentaje sin denominador. Las columnas pct están en escala 0–100. Las pestañas de modelos incluyen la fórmula y las fusiones de categorías del proyecto.")
tabs <- c(list(Resumen=summary_table(allm),Guia=data.frame(Metodos_post_hoc=guide),Modelos=allm),tabs)
wb <- createWorkbook()
for(n in names(tabs)){
 b <- as.data.frame(tabs[[n]])
 if(all(c("N","n")%in%names(b)))names(b)[names(b)=="n"] <- "conteo"
 b[] <- lapply(b,function(v){if(is.factor(v))v <- as.character(v);if(is.numeric(v))v[!is.finite(v)] <- NA;v})
 addWorksheet(wb,n,gridLines=FALSE)
 writeDataTable(wb,n,b,tableStyle="TableStyleMedium2",keepNA=n%in%c("F","Rastro","G_crudo","C2"),na.string=na)
 freezePane(wb,n,firstActiveRow=2,firstActiveCol=if(n=="Guia")1 else 2)
 widths <- sapply(names(b),function(j)if(is.numeric(b[[j]]))max(14,nchar(j)+5) else min(64,max(15,nchar(j)+5,nchar(as.character(b[[j]]))+3,na.rm=T)))
 setColWidths(wb,n,seq_along(b),if(n=="Guia")112 else widths)
 ix <- which(names(b)%in%c("ajuste","fusion","minimos","Metodos_post_hoc"))
 if(length(ix)){
 addStyle(wb,n,createStyle(wrapText=T,valign="center"),rows=2:(1+nrow(b)),cols=ix,gridExpand=T)
 setRowHeights(wb,n,2:(1+nrow(b)),75)
 }
 ix <- which(sapply(b,is.double)&!names(b)%in%c("N","eventos","n","N_grupo","N_ref","ev_grupo","ev_ref","SESIONES","total","cesareas"))
 if(length(ix))addStyle(wb,n,createStyle(numFmt="0.0000"),rows=2:(1+nrow(b)),cols=ix,gridExpand=T)
}
file <- paste0(out,"RESULTADOS_REVISION.xlsx")
saveWorkbook(wb,file,overwrite=T)
for(n in names(tabs)){
 v <- read.xlsx(file,n,check.names=FALSE)
 stopifnot(nrow(v)==nrow(tabs[[n]]))
 for(j in which(sapply(tabs[[n]],is.numeric))){
 x <- tabs[[n]][[j]]; ok <- is.finite(x)
 stopifnot(isTRUE(all.equal(as.numeric(v[[j]][ok]),as.numeric(x[ok]),tolerance=1e-10)))
 }
}
res <- read.xlsx(file,"Resumen")
stopifnot(isTRUE(all.equal(res,summary_table(read.xlsx(file,"Modelos")))))
rows <- apply(res,1,function(x)paste0("| ",paste(trimws(x),collapse=" | ")," |"))
report <- c("| Análisis post hoc | N | Eventos | RRa (IC 95 %) | Clasificación |","|---|---:|---:|---|---|",rows,"",readLines("scripts/revision_q1/interpretacion.md"))
writeLines(report,paste0(out,"INFORME_REVISION.md"))
writeLines(capture.output(sessionInfo()),paste0(out,"sessionInfo_fase2.txt"))
# Verificaciones de las cifras que aparecen en el texto
gettab <- function(n)read.xlsx(file,n)
aa <- gettab("A2"); ff <- gettab("F"); pp <- gettab("Prevalencias")
stopifnot(sum(aa$n[aa$poblacion=="P0"&aa$estrato=="SESIONES"&aa$SESIONES>=6],na.rm=T)==204,
 gettab("A1")$N[1]==1649,gettab("A1")$SI[1]==1150,
 sum(aa$n[aa$poblacion=="P0"&aa$estrato=="origen"&aa$origen==na],na.rm=T)==1108,
 all(round(gettab("A3")$DR_pp[c(1,4)],2)==c(-2.94,-2.18)),tail(gettab("C1")$ev_ref,1)==79,
 diff(c(r$N,tail(gettab("D")$N,1)))==26,
 all(pp$conteo[pp$poblacion=="P2"&pp$codigo=="Previa"]==c(29,1)),
 gettab("E3")$pred_gt1[2]==105,
 round(gettab("E2_umbral")$delta_pp[50],2)==-19.95,
 all(round(unlist(gettab("Quito")[3,c("RR_corr","LI","LS")]),2)==c(.74,.68,.80)),
 all(round(as.numeric(ff$pct_ces[ff$tipo=="Sin clasificar" & ((ff$year=="Total" & ff$PSICO!="Total") | (ff$year=="2020" & ff$PSICO=="Total"))]),2)==c(27.48,28.62,72.02)),
 all(round(gettab("G_crudo")$pct[1:4],2)==c(13.71,14.87,5.97,5.96)),
 all(gettab("H3")$pares[10:12]==c(1,0,0)))
# Copia paginada a partir de la tabla validada y el mismo texto Markdown
library(grid)
cairo_pdf(paste0(out,"INFORME_REVISION.pdf"),width=8.27,height=11.69,family="DejaVu Sans")
ink <- "#14314A";teal <- "#006960"
put <- function(txt,x,y,size=10,bold=FALSE,col=ink)grid.text(txt,x,y,just="left",gp=gpar(fontsize=size,col=col,fontface=if(bold)2 else 1))
for(page in 1:2){
 grid.newpage()
 put("HGDC    /    PSICOPROFILAXIS OBSTÉTRICA                                     2018–2023",.055,.96,10,T,teal)
 put(paste("Revisión post hoc    ·   ",page,"/ 2"),.055,.032,9,T,teal)
 if(page==1){
 for(i in 0:nrow(res)){
 yy <- .915-i*.0224
 grid.rect(.5,yy,.91,.0224,gp=gpar(fill=if(i==0)ink else if(i%%2)"#EAF3F4" else "#F8FAFC",col=NA))
 vals <- if(i==0)c("Análisis","N","Eventos","RRa (IC 95 %)","Clasificación") else unlist(res[i,])
 for(j in 1:5)put(vals[j],c(.055,.32,.396,.49,.712)[j],yy,8.7,i==0,if(!i)"white" else if(j==5)teal else ink)
 }
 }else{
 put("Interpretación post hoc",.055,.91,17,T)
 yy <- .86
 for(p in report[(which(report=="## Interpretación post hoc")+1):length(report)]){
 if(!nzchar(p))next
 for(line in strwrap(gsub("**","",p,fixed=T),width=89)){
 put(line,.055,yy,10.3)
 yy <- yy-.017
 }
 yy <- yy-.013
 }
 stopifnot(yy>.035)
 }
}
dev.off()
writeLines(capture.output(sessionInfo()),paste0(out,"sessionInfo_fase2.txt"))
