# Niche Analysis (OMI, Doledec et al. 2000): EB, NB and NP are measured on the axes of the same
# OMI as the other results (centred PCA, standardized by default)
a<-araca_data()
ids<-intersect(rownames(a$hel),rownames(a$envi))
sp<-read_example("nema_araca.csv")[ids,]
sp<-sp[,vapply(sp,is.numeric,logical(1))]; sp[is.na(sp)]<-0; sp<-sp[,colSums(sp)>0]
env<-a$envi[ids,]
dudi<-ade4::dudi.pca(env,center=TRUE,scale=TRUE,scannf=FALSE)
omi<-ade4::niche(dudi,data.frame(sp),scannf=FALSE)
e1<-EBNB(sp,env,1,omi=omi)
e2<-EBNB(sp,env,1,scale=TRUE)
check("EBNB on the OMI of the analysis equals EBNB with the same (standardized) PCA",isTRUE(all.equal(unname(as.matrix(e1)),unname(as.matrix(e2)))))
sc<-omi$ls[,1]
check("NP inside the range of the site scores and NB, EB >= 0",all(e1$NP>=min(sc)-1e-9&e1$NP<=max(sc)+1e-9)&&all(e1$NB>=0)&&all(e1$EB>=0))
j<-which.max(colSums(sp))
w<-sp[,j]/sum(sp[,j])
check("NP is the abundance-weighted mean and NB twice the weighted SD",
      isTRUE(all.equal(e1$NP[j],sum(w*sc)))&&isTRUE(all.equal(e1$NB[j],2*sqrt(sum(w*(sc-sum(w*sc))^2)))))
check("EB is the range of the scores where the species occurs",isTRUE(all.equal(e1$EB[j],diff(range(sc[sp[,j]>0])))))
