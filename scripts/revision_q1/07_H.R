tabs$H1 <- data.frame(analisis=c("S5","S9"),contenido=c("Valor E para el punto y límite más cercano a 1","Z35.6 en P2, descriptivo"),tabla=c("S1b","S1f"),fuente=c("05_evalues.csv","05_S9_Z356.csv"),motivo_omision=na)
tabs$S5 <- read.csv("productos/csv/05_evalues.csv",fileEncoding="UTF-8-BOM")
tabs$S9 <- read.csv("productos/csv/05_S9_Z356.csv",fileEncoding="UTF-8-BOM")
library(dagitty)
lines <- readLines("scripts/10_figureS1_dag_EN.R")
eval(parse(text=lines[6:37]))
fixed <- panels$A
fixed$edges <- c(grep("Mode",fixed$edges,invert=T,value=T),"X -> Y")
graphs <- list(original=make_dag(panels$A),corregido=make_dag(fixed))
writeLines(as.character(graphs$corregido),paste0(out,"DAG_A_corregido.txt"))
tabs$H2 <- bind_rows(lapply(names(graphs),function(n)bind_rows(lapply(c(TRUE,FALSE),function(lat)bind_rows(lapply(c(FALSE,TRUE),function(sel){
 g <- graphs[[n]]
 if(!lat)latents(g) <- character()
 if(!sel)adjustedNodes(g) <- character()
 stopifnot(isAcyclic(g))
 sets <- adjustmentSets(g,type="minimal")
 data.frame(DAG=n,latentes=lat,seleccion=sel,suficiente=isAdjustmentSet(g,fixed$model),minimos=if(length(sets))paste(sapply(sets,function(q)paste(sort(q),collapse=", ")),collapse=" / ") else "Ninguno")
}))))))
d1 <- readRDS("bases_derivadas/AUDITORIA_DERIVADAS_FASE1.rds")
stopifnot(all(d1$ROW_ID==d$ROW_ID))
keys <- data.frame(madre=d1$FECHA_NAC_MADRE_PARSEADA,parto=d$FECHA_PARTO,sexo=a$SEXO_RN1,peso=a$PESO_RN1_VALIDADO,via=d$TIPO_PARTO,EG=d$EG)
keys$madre[is.na(d$EDAD_AL_PARTO)|d$EDAD_AL_PARTO<9] <- NA
keys$sexo[!keys$sexo%in%c("M","F","MASCULINO","FEMENINO")] <- NA
tabs$H3 <- bind_rows(lapply(c("P0","P1T","P2"),function(p)bind_rows(lapply(c(2,4,6,0),function(k){
 v <- if(k)keys[seq_len(k)] else a
 j <- which(d[[p]] & (k==0|complete.cases(v)))
 gid <- vctrs::vec_group_id(v[j,])
 freq <- tabulate(gid)
 data.frame(poblacion=p,criterio=if(k)paste(names(v),collapse=" + ") else "Fila limpia completa, incluidos faltantes",evaluables=length(j),grupos=sum(freq>1),filas=sum(freq[freq>1]),excedentes=sum(freq-1),pares=sum(choose(freq,2)))
}))))
print(tabs$H2);print(tabs$H3)
saveRDS(tabs,paste0(out,"AH.rds"))
