did=many(lapply(1:2,function(i){
 d=p[i==1|Federation!="RPS"]
 m=loadobj(paste0("did",i));res=as.data.table(m,keep.rownames="Block")
 res[,Block:=trimws(Block)]
 res[Block=="Av_tot_eff",Block:="Average_Total_Effect"]
 res[,Time:=NULL]
 res[,':='(muestra=if(i==1)"muestra principal"else "sin RPS",levantadores=nu(d$gid),
  switchers_TU=nu(d[dir_main=="T->U",gid]),segundos=if(file.exists(file.path(work,paste0("elapsed",i,".rds"))))loadobj(paste0("elapsed",i))else NA_real_)]
 res
}))
emit("dcdh_rps",did)
