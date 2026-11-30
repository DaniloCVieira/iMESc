# Classic Statistics (Options, tool 15): results checked against the base R / vegan functions
ex<-araca_data()
envi<-ex$envi
season<-cs_factor(envi,"season")
check("factor aligned to the rows of the Datalist",length(season)==nrow(envi)&&nlevels(season)>=2)
check("p-values formatted for display",identical(cs_fmt_p(c(0.0001,0.0312,NA)),c("< 0.001","0.031","")))
# 1. assumptions
a<-cs_assumptions(envi,c("Chl","TOC"),season,"none",0.05)
nt<-a$tables[["Normality (Shapiro-Wilk)"]]
x<-envi$Chl[season==levels(season)[1]]
check("Shapiro-Wilk per group as shapiro.test",isTRUE(all.equal(nt$p[nt$Variable=="Chl"&nt$Group==levels(season)[1]],shapiro.test(x[!is.na(x)])$p.value)))
ht<-a$tables[["Homogeneity of variances"]]
check("Bartlett as bartlett.test",isTRUE(all.equal(ht$p[ht$Variable=="Chl"&ht$Test=="Bartlett"],bartlett.test(envi$Chl,season)$p.value)))
z<-abs(envi$Chl-ave(envi$Chl,season,FUN=median))
check("Levene (median) as the ANOVA of the absolute deviations",isTRUE(all.equal(ht$p[ht$Variable=="Chl"&ht$Test=="Levene (median)"],anova(lm(z~season))[1,5])))
check("assumption plots",inherits(a$plot_fun("qq",NULL,12),"ggplot")&&inherits(a$plot_fun("hist","Chl",12),"ggplot"))
check("log10 of non-positive values is reported, not an error",{
  b<-cs_assumptions(envi,c("TOC","Chl"),NULL,"log10")
  any(grepl("TOC",b$notes))||all(envi$TOC>0)
})
# 2. two groups
l2<-levels(season)[1:2]
w<-cs_two_groups(envi,"Chl",season,l2,"welch")
tt<-t.test(envi$Chl[season==l2[1]],envi$Chl[season==l2[2]])
check("Welch t as t.test",isTRUE(all.equal(w$tables[["Test results"]]$p,tt$p.value)))
mw<-cs_two_groups(envi,"Chl",season,l2,"mannwhitney")
check("Mann-Whitney as wilcox.test",isTRUE(all.equal(mw$tables[["Test results"]]$p,suppressWarnings(wilcox.test(envi$Chl[season==l2[1]],envi$Chl[season==l2[2]],exact=FALSE)$p.value))))
site<-cs_factor(envi,"site")
pt<-tryCatch(cs_two_groups(envi,"Chl",season,l2,"paired_t",pair=site),error=function(e) e)
check("paired t: pairs matched by the Pairs factor (or a clear message)",!inherits(pt,"error")||grepl("pair",conditionMessage(pt)))
check("two groups: same levels refused",inherits(tryCatch(cs_two_groups(envi,"Chl",season,c(l2[1],l2[1])),error=function(e) e),"error"))
check("two groups plots",inherits(w$plot_fun("box",NULL,12),"ggplot")&&inherits(w$plot_fun("mean","Chl",12),"ggplot"))
# 3. ANOVA (fixed and random factors, crossed or nested; classical with fixed factors only)
fa<-function(name,type="fixed",nest=NA) data.frame(name=name,type=type,nest=nest,stringsAsFactors=FALSE)
depth<-cs_factor(envi,"depth.area")
dsg<-data.frame(season=season,depth.area=depth)
an<-cs_anova(envi,c("Chl","TOC"),dsg["season"],fa("season"))
ref<-summary(aov(envi$Chl~season))[[1]]
check("one-way ANOVA as aov",isTRUE(all.equal(an$tables[["ANOVA table"]]$p[1],ref[1,5])))
check("Tukey post-hoc as TukeyHSD",{
  tk<-TukeyHSD(aov(Chl~season,data=data.frame(Chl=envi$Chl,season=season)))$season
  ph<-an$tables[["Post-hoc comparisons"]]
  isTRUE(all.equal(ph$`p adj`[ph$Variable=="Chl"],unname(tk[,"p adj"])))
})
kw<-cs_anova(envi,"Chl",dsg["season"],fa("season"),method="kruskal")
check("Kruskal-Wallis as kruskal.test",isTRUE(all.equal(kw$tables[["Kruskal-Wallis table"]]$p,kruskal.test(envi$Chl,season)$p.value)))
wa<-cs_anova(envi,"Chl",dsg["season"],fa("season"),method="welch")
check("Welch's ANOVA as oneway.test",isTRUE(all.equal(wa$tables[["Welch's ANOVA table"]]$p,oneway.test(Chl~season,data=data.frame(Chl=envi$Chl,season=season))$p.value)))
a2<-cs_anova(envi,"Chl",dsg,rbind(fa("season"),fa("depth.area")),ss="I")
ref2<-summary(aov(Chl~season*depth,data=data.frame(Chl=envi$Chl,season=season,depth=depth)))[[1]]
check("two-way ANOVA (fixed factors, Type I) as aov",isTRUE(all.equal(a2$tables[["ANOVA table"]]$p[1:3],unname(ref2[1:3,5]))))
a2b<-cs_anova(envi,"Chl",dsg,rbind(fa("season"),fa("depth.area")),ss="II",exclude="seasonxdepth.area")
dd<-data.frame(y=envi$Chl,s=season,d=depth); dd<-dd[complete.cases(dd),]
ss_s<-sum(resid(lm(y~d,dd))^2)-sum(resid(lm(y~s+d,dd))^2)
check("Type II sum of squares of the first factor (interaction excluded)",isTRUE(all.equal(a2b$tables[["ANOVA table"]]$`Sum Sq`[1],ss_s)))
check("two-way plots",inherits(a2$plot_fun("mean",NULL,12),"ggplot")&&inherits(a2$plot_fun("resqq",NULL,12),"ggplot"))
# mixed and nested models (Underwood 1997, as the GAD package)
set.seed(3)
d3<-expand.grid(rep=1:3,B=paste0("b",1:4),A=c("a1","a2","a3"))
d3$y<-rnorm(nrow(d3))+as.integer(d3$A)*0.8+rep(rnorm(4),each=3)[as.integer(d3$B)]
am<-anova(lm(y~A*B,data=d3))
mx<-cs_anova(d3,"y",d3[,c("A","B")],rbind(fa("A"),fa("B","random")),posthoc="snk",ph_factor="A")
tb<-mx$tables[["ANOVA table"]]
check("mixed model: fixed A over AxB, F and p from the F distribution",isTRUE(all.equal(tb$F[1],am$`Mean Sq`[1]/am$`Mean Sq`[3]))&&
        isTRUE(all.equal(tb$p[1],pf(tb$F[1],2,6,lower.tail=FALSE))))
check("mixed model: random B over the residual",isTRUE(all.equal(tb$F[2],am$`F value`[2])))
ph<-mx$tables[["Post-hoc comparisons"]]
check("SNK with the denominator of A (AxB, 6 df)",all(ph$`SE from`=="AxB")&&isTRUE(all.equal(ph$p[1],ptukey(ph$q[1],3,6,lower.tail=FALSE))))
rc<-mx$tables[["Residual checks"]]
v<-tapply(d3$y,interaction(d3$A,d3$B),var)
check("Cochran's C = largest variance / sum of the variances",isTRUE(all.equal(rc$`Cochran C`,max(v)/sum(v))))
d4<-expand.grid(rep=1:4,site=1:3,zone=c("z1","z2","z3"))
d4$y<-rnorm(nrow(d4))+as.integer(factor(d4$zone))*1.5+rep(rnorm(9),each=4)
an4<-anova(lm(y~zone/factor(site),data=d4))
ne<-cs_anova(d4,"y",data.frame(zone=d4$zone,Site=factor(d4$site)),rbind(fa("zone"),fa("Site","random","zone")))
check("nested: Zone over Site(Zone)",isTRUE(all.equal(ne$tables[["ANOVA table"]]$F[1],an4$`Mean Sq`[1]/an4$`Mean Sq`[2])))
check("EMS and components tables",!is.null(ne$tables[["Expected mean squares"]])&&!is.null(ne$tables[["Components of variation"]]))
sw<-cs_anova(d3,"y",d3[,c("A","B")],rbind(fa("A"),fa("B")),posthoc="snk",ph_factor="A",ph_within="B")
check("SNK within levels of the other factor",nrow(sw$tables[["Post-hoc comparisons"]])==12&&all(sw$tables[["Post-hoc comparisons"]]$`SE from`=="Res"))
# 4. association
co<-cs_correlation(envi,c("Chl","TOC","MUD"),"spearman","holm")
ct<-suppressWarnings(cor.test(envi$Chl,envi$TOC,method="spearman",exact=FALSE))
tb<-co$tables[["Correlation tests"]]
check("Spearman as cor.test",isTRUE(all.equal(tb$rho[1],unname(ct$estimate)))&&isTRUE(all.equal(tb$p[1],ct$p.value)))
check("Holm correction",isTRUE(all.equal(tb$`p adj`,p.adjust(tb$p,"holm"))))
check("correlation plots",inherits(co$plot_fun("heat",NULL,12),"ggplot")&&inherits(co$plot_fun("scatter",NULL,12),"ggplot"))
ctg<-cs_contingency(season,depth,"season","depth.area")
ch<-suppressWarnings(chisq.test(table(season,depth)))
check("chi-square as chisq.test",isTRUE(all.equal(ctg$tables$Test$p,ch$p.value)))
check("Fisher's test",{
  f<-cs_contingency(season,depth,"season","depth.area",test="fisher",simulate=TRUE,seed=1)
  f$tables$Test$p>=0&&f$tables$Test$p<=1
})
# 5. regression
rg<-cs_regression(envi,"Chl",c("TOC","MUD"),"season")
ref<-summary(lm(Chl~TOC+MUD+season,data=data.frame(envi,season=season)))
check("regression coefficients as lm",isTRUE(all.equal(unname(rg$tables$Coefficients$Estimate),unname(ref$coefficients[,1]))))
check("R squared as lm",isTRUE(all.equal(rg$tables[["Model fit"]]$`R squared`,ref$r.squared)))
check("VIF table with 2 numeric predictors",!is.null(rg$tables[["Collinearity (VIF)"]]))
check("regression plots",all(vapply(c("obsfit","resfit","resqq","cook"),function(tp) inherits(rg$plot_fun(tp,NULL,12),"ggplot"),logical(1))))
# 7. ANOSIM and Mantel
hel<-ex$hel
gh<-cs_factor(hel,"season")
an7<-cs_anosim(hel,gh,"bray","none",perm=199,seed=1)
set.seed(1); ref<-vegan::anosim(vegan::vegdist(hel,"bray"),gh,permutations=199)
check("ANOSIM as vegan::anosim",isTRUE(all.equal(an7$tables[["Global test"]]$R,unname(ref$statistic))))
check("pairwise ANOSIM for each pair of groups",nrow(an7$tables[["Pairwise tests"]])==choose(nlevels(gh),2))
ids<-intersect(rownames(hel),rownames(envi))
dx<-cs_dist(hel[ids,],"bray"); dy<-cs_dist(envi[ids,c("Chl","TOC","MUD")],"euclidean","standardize")
m<-cs_mantel(dx,dy,perm=199,seed=1)
set.seed(1); mref<-vegan::mantel(dx,dy,permutations=199)
check("Mantel as vegan::mantel",isTRUE(all.equal(m$tables[["Mantel test"]]$r,unname(mref$statistic))))
co2<-data.frame(x=c(-45,-46,-45.5),y=c(-23,-24,-23.5),row.names=c("a","b","c"))
g<-cs_geo_dist(co2)
check("great-circle distance in km (1 degree of latitude about 111 km)",abs(as.matrix(cs_geo_dist(data.frame(x=c(0,0),y=c(0,1))))[1,2]-111.2)<0.5&&attr(g,"unit")=="km")
check("Bray-Curtis refused on negative values",inherits(tryCatch(cs_dist(scale(envi[,1:3]),"bray"),error=function(e) e),"error"))
check("display keeps p-values as text",is.character(cs_display(tb)$p))
