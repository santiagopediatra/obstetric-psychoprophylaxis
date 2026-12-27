# Execute with Rscript from the repository root.
args <- commandArgs(trailingOnly=TRUE)
mode <- if(length(args)) args[1] else "public"
stopifnot(mode %in% c("public","frequentist","full"))
read_result <- function(name)read.csv(paste0("results/tables/",name,".csv"),fileEncoding="UTF-8-BOM")
compare <- function(x,y)stopifnot(isTRUE(all.equal(x,y,tolerance=1e-9,check.attributes=FALSE)))
if(mode=="public"){
  for(f in list.files(c("scripts","reproducibility"),pattern="[.]R$",recursive=TRUE,full.names=TRUE))invisible(parse(f))
  primary <- read_result("04_resultados_modelos")
  tab <- read_result("06_tabla2")
  stopifnot(identical(setdiff(primary$Variable,tab$Variable),"REANIMACION"))
  compare(primary[match(tab$Variable,primary$Variable),],tab)
  p <- primary[primary$Variable=="CESAREA",]
  stopifnot(nrow(p)==1,p$N==17612,p$eventos==3175,all(round(c(p$RP_aj,p$RP_aj_li,p$RP_aj_ls),2)==c(.86,.79,.93)))
  compare(read_result("Modelos")$RRa[1],p$RP_aj)
  source("reproducibility/render.R",local=TRUE)
  stopifnot(sum(bins$n)==2000,all(file.exists(file.path("build",list.files("results/figures")))))
  cat("Aggregate checks and rendering completed. Output in build/.\n")
} else {
  stopifnot(getRversion()=="4.5.0")
  inputs <- file.path("bases_limpias",c("BASE_OBSTETRICA_LIMPIA_2018_2023.rds","COHORTE_PSICOPROFILAXIS_2018_2023.rds"))
  if(!all(file.exists(inputs))) stop("Restricted inputs required. See data/README.md.")
  if(mode=="full" && !file.exists("CALDERON_TOTAL 2018-2023.csv"))stop("The reporting stage requires the restricted source CSV.")
  if(any(dir.exists(c("bases_derivadas","productos","figures"))))stop("Use a fresh working copy to avoid overwriting analytical output.")
  run <- function(f){
    status <- system2(file.path(R.home("bin"),"Rscript"),file.path("scripts",f))
    if(status!=0)stop(f," failed")
  }
  for(f in c("01_auditoria.R","02_poblaciones.R","03_descriptivos.R","04_modelos.R"))run(f)
  compare(read.csv("productos/csv/04_resultados_modelos.csv",fileEncoding="UTF-8-BOM"),read_result("04_resultados_modelos"))
  if(mode=="full"){
    for(f in c("05_sensibilidad.R","06_tablas_figuras.R","07_paquete_redaccion.R","07_figura1_flujo.R","09_figure3_tipping_EN.R","10_figureS1_dag_EN.R","12_bernoulli_refit_ppc.R"))run(f)
  } else {
    for(f in c("05_evalues","05_S9_Z356"))stopifnot(file.copy(paste0("results/tables/",f,".csv"),"productos/csv"))
  }
  dir.create("productos/revision_q1",showWarnings=FALSE)
  for(f in c("09_ejecutar.R","10_final.R"))run(file.path("revision_q1",f))
  for(n in c("Modelos","Wald","Detalle","Sensibilidad")){
    f <- if(n=="Modelos")"RESULTADOS_REVISION" else "Revision_final_post_hoc"
    x <- openxlsx::read.xlsx(paste0("productos/revision_q1/",f,".xlsx"),n)
    y <- read_result(n)
    for(j in which(vapply(x,is.numeric,logical(1))))compare(x[[j]],y[[j]])
  }
  cat("Restricted model checks completed. Keep all generated output private.\n")
}
