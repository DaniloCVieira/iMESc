# Global search of the iMESc tools (sidebar box, Ctrl+K).
# The index below is written by hand: one entry per destination, with the steps that the browser
# runs to get there (inst/www/imesc_search.js). Every new tool or tab needs its entry here.
# Steps:
#   menu  - sidebar menu item (tabName)
#   tab   - tab of a tabsetPanel/navbarPage/navlistPanel: link a[data-value=v] inside the selector
#   text  - tab without a value: link inside the selector whose text contains v
#   picker- pickerInput (full DOM id) set to the value v
#   click - element to click (e.g. a toolbar button)
# data = TRUE: the destination only exists after a Datalist is created.

imesc_search_index<-function(){
  help_url<-"https://danilocvieira.github.io/iMESc_help/"
  M<-function(v) list(t="menu",v=v)
  TB<-function(sel,v) list(t="tab",sel=sel,v=v)
  TX<-function(sel,v) list(t="text",sel=sel,v=v)
  PK<-function(id,v) list(t="picker",id=id,v=v)
  CK<-function(sel) list(t="click",sel=sel)
  E<-function(name,path,desc,kw="",steps=list(),help="",data=TRUE,group=strsplit(path," \u203a ")[[1]][1])
    list(name=name,path=path,desc=desc,kw=kw,steps=steps,help=if(nzchar(help)) paste0(help_url,"#",help) else "",data=data,group=group)

  # shortcuts to the main containers
  DESC<-function(v) list(M("menu_explore"),TB("#module_desctools-desc_options",v))
  TEMP<-function(a) c(DESC("tab10"),list(PK("module_desctools-temporal_descriptives-analysis",a)))
  BIO<-function(v) list(M("menu_div"),TB("#module_divtools",v))
  SP<-function(v) list(M("menu_maps2"),TB("#sptools_panels-mode",v))
  AC<-function(v) c(SP("autocorr"),list(TB("#sptools_panels-autocorr-ac_tab",v)))
  SOM<-function(v) list(M("menu_som"),TB("#module_supersom-som_tab",v))
  HC<-function(v) list(M("menu_hc"),TB("#module_hc-tabs_view",v))
  HCS<-function(v) c(HC("tab2"),list(TB("#module_hc-scree_plot-suggestion_tabs",v)))
  KM<-function(v) list(M("menu_kmeans"),TB("#module_kmeans-kmeans_tab",v))
  DB<-function(v) list(M("menu_dbscan"),TB("#module_dbscan-tabs",v))
  SL<-function(v) list(M("menu_sl"),TB("#module_sl-tab",v))
  RES<-function(v) c(SL("tab2"),list(TB("#module_sl-caret_results-tab2",v)))
  PERF<-function(v) c(RES("t2"),list(TB("#module_sl-caret_results-performance_nav",v)))
  TOOL<-function(v) list(TB("#preproc-toolbar-radio_cogs",v))
  OPT<-function(i) list(TB("#preproc-toolbar-radio_cogs","tool2"),CK(paste0("#preproc-toolbar-tool2-tool_kit_",i)))
  CS<-function(g,tabs,v) c(OPT(15),list(TB("#preproc-toolbar-tool2-classic-cs_group",g),TB(paste0("#preproc-toolbar-tool2-classic-",tabs),v)))
  F3<-function(v) c(TOOL("tool3"),list(TB("#preproc-toolbar-tool3-tabs_tool3",v)))
  F4<-function(txt) c(TOOL("tool4"),list(TX("#preproc-toolbar-tool4-tabs_tool4",txt)))
  B<-" \u203a "
  PP<-"Pre-processing"; OP<-paste0(PP,B,"Options"); DT<-"Descriptive tools"; BT<-"Biodiversity tools"
  ST<-"Spatial Tools"; UA<-"Unsupervised Algorithms"; SA<-"Supervised Algorithms"

  idx<-list(
    # ---- Home ------------------------------------------------------------------------------
    E("Home","Home","Welcome page of iMESc.","inicio start welcome",list(M("menu_intro")),"",data=FALSE),
    E("Video tutorials","Home",
      "Tutorial videos of each module.","videos tutorial aula como usar",list(M("menu_intro"),TB("#intro_tabs","intro6")),"",data=FALSE),
    E("Publication / how to cite","Home","Reference of the iMESc paper.","citation cite citar artigo paper referencia",
      list(M("menu_intro"),TB("#intro_tabs","intro7")),"",data=FALSE),
    E("News","Home","What is new in each version.","novidades changelog versao version",list(M("menu_intro"),TB("#intro_tabs","news")),"",data=FALSE),
    E("iMESc help (user guide)","Help","Opens the user guide in a new browser tab.","manual guia ajuda documentation docs",list(),"",data=FALSE,group="Help"),

    # ---- Pre-processing toolbar ---------------------------------------------------------------
    E("Create Datalist",PP,"Upload your files or load example data into a new Datalist.",
      "upload import carregar dados importar planilha csv xlsx example data exemplo novo datalist",
      list(CK("#preproc-create_datalist")),"create-a-datalist",data=FALSE),
    E("Use example data",paste0(PP,B,"Create Datalist"),"Load the example datasets (Araca Bay nematodes, FZA chlorophyll...).",
      "example exemplo demo nema_araca envi_araca chl_fza drivers_fza",list(CK("#preproc-create_datalist")),"use-example-data",data=FALSE),
    E("Savepoint",PP,"Save or load the whole session (all Datalists and models) as a file.",
      "save session salvar sessao carregar load rds backup",list(CK("#savepoint_out")),"savepoint",data=FALSE),
    E("Filter observations",PP,"Remove rows: NAs, zero variance, by factor levels, by ID, by time or one by one.",
      "filtrar linhas rows remove amostras samples subset",TOOL("tool3"),"filter-observations"),
    E("Remove NAs (rows)",paste0(PP,B,"Filter observations"),"Remove observations with missing values.",
      "missing na faltantes remover linhas",F3("tab1"),"filter-observations"),
    E("Filter by factors",paste0(PP,B,"Filter observations"),"Keep observations of chosen factor levels (tree or subset).",
      "subset fator niveis levels selecionar grupos",F3("tab3"),"filter-observations"),
    E("Match IDs with Datalist",paste0(PP,B,"Filter observations"),"Keep the observations that exist in another Datalist.",
      "ids correspondencia match rows linhas comuns",F3("tab2"),"filter-observations"),
    E("Filter by time",paste0(PP,B,"Filter observations"),"Keep observations within a time interval (Datalists with a Temporal-Attribute).",
      "periodo intervalo datas tempo date range",F3("tab6"),"filter-observations"),
    E("Filter variables",PP,"Remove columns: rare variables, correlated variables, near-zero variance or by hand.",
      "filtrar colunas columns remove variaveis",TOOL("tool4"),"filter-variables"),
    E("Remove rare species (value-based)",paste0(PP,B,"Filter variables"),"Remove variables by abundance, frequency or singletons.",
      "raras rare abundancia frequencia singletons especies raras abund freq",F4("Value-based"),"value-based-removal"),
    E("Correlation-based removal",paste0(PP,B,"Filter variables"),"Remove one of each pair of highly correlated variables (caret findCorrelation).",
      "multicolinearidade collinearity correlated correlacionadas cutoff findcorrelation redundancia",F4("Correlation based"),"correlation-based"),
    E("Near zero variance",paste0(PP,B,"Filter variables"),"Remove variables with (near) zero variance.",
      "variancia zero constante nzv constant",F4("Near zero"),"near-zero-variance"),
    E("Transformations",PP,"Transform, scale or center the Numeric-Attribute.",
      "transformacao transform hellinger log log10 log2 sqrt raiz quadrada fourth root box-cox boxcox yeo-johnson yeojohnson chi-square presence absence presenca ausencia total max range frequency scale center padronizar normalizar z-score standardize escalonar",
      TOOL("tool5"),"transformations"),
    E("Data imputation",PP,"Fill in missing values (knn, bagging, median, pmm, random forest, cart).",
      "imputacao imputation missing values na faltantes knnimpute bagimpute medianimpute pmm preencher",TOOL("tool6"),"data-imputation"),
    E("Data partition",PP,"Split the observations into training and test sets.",
      "particao split train test treino teste holdout validacao",TOOL("tool7"),"data-partition"),
    E("Aggregate",PP,"Summarize observations by groups (mean, sum, median, sd...).",
      "agregar agrupar group by media soma medias por grupo",TOOL("tool8"),"aggregate"),
    E("Create palette",PP,"Create a new color palette for the plots.","cores colors paleta palette gradiente",TOOL("tool9"),"create-palette"),
    E("Rename Datalist",OP,"Rename a Datalist.","renomear nome",OPT(1),"rename-datalist"),
    E("Merge Datalists",OP,"Join Datalists by rows or by columns.","juntar combinar merge join unir bind",OPT(2),"merge-datalists"),
    E("Exchange Attributes",OP,"Move attributes between Datalists.","trocar atributos exchange",OPT(3),"exchange-attributes"),
    E("Replace Attributes",OP,"Replace an attribute of a Datalist with a new file.","substituir atributo replace upload",OPT(4),"replace-attributes"),
    E("Edit Datalist columns",OP,"Rename, convert or remove columns; concatenate factors.","editar colunas renomear colunas concatenate factors concatenar fatores tipo",OPT(5),"edit-datalist-columns"),
    E("Edit model names",OP,"Rename or delete saved models.","modelos nomes renomear modelo",OPT(6),"edit-model-names"),
    E("Transpose Datalist",OP,"Swap rows and columns.","transpor transpose linhas colunas",OPT(7),"transpose-datalist"),
    E("SHP toolbox",OP,"Create, crop and manage shapes (base shape, layers).","shapefile shape poligono polygon mapa base shape layer recortar crop",OPT(8),"shp-toolbox"),
    E("Edit Temporal-Attribute",OP,"Read, convert and edit the dates of the Temporal-Attribute.","datas dates formato date format tempo time",OPT(9),"edit-temporal-attribute"),
    E("Temporal Features",OP,"Create lags, leads, rolling statistics, differences, anomalies and seasonal terms.",
      "lags lag defasagem lead rolling media movel moving average anomalia anomaly diferenca diff sazonal seasonal feature engineering preditores temporais decaimento",
      OPT(10),"temporal-features"),
    E("Spatio-temporal Features",OP,"Spatial lags and neighbour statistics through time.",
      "spatial lag vizinho nearest neighbour neighbor distancia espaco-temporal",OPT(11),"spatio-temporal-features"),
    E("Outlier Handling",OP,"Detect and treat outliers (robust z, Tukey, GESD, Hampel, Mahalanobis...).",
      "outliers discrepantes valores extremos mad iqr tukey gesd hampel mahalanobis z-score",OPT(12),"outlier-handling"),
    E("SMOTE",OP,"Create synthetic observations to balance classes or rare values.",
      "desbalanceamento imbalance oversampling balancear classes raras sinteticos",OPT(13),"smote"),
    E("Run Script",OP,"Run R code on the Datalists.","codigo r code script programar",OPT(14),"run-script"),
    E("Classic Statistics",OP,"Classic tests: parametric, non-parametric and multivariate.",
      "estatistica classica testes hipotese hypothesis tests",OPT(15),"options-classic-statistics"),
    E("Test assumptions (normality, homogeneity)",paste0(OP,B,"Classic Statistics"),"Normality and homogeneity of variances.",
      "normalidade shapiro levene bartlett homocedasticidade pressupostos assumptions",CS("par","cs_tabs_par","as"),"parametric-1.-assumptions"),
    E("t tests",paste0(OP,B,"Classic Statistics"),"Welch, Student, paired and one-sample t tests.","teste t student welch pareado paired uma amostra one-sample valor de referencia",CS("par","cs_tabs_par","tg"),"parametric-2.-t-tests"),
    E("ANOVA",paste0(OP,B,"Classic Statistics"),"ANOVA with fixed, random and nested factors; post-hoc Tukey and SNK.",
      "analise de variancia anova tukey snk post-hoc fatorial nested aninhado",CS("par","cs_tabs_par","an"),"parametric-3.-anova"),
    E("Correlation test",paste0(OP,B,"Classic Statistics"),"Pearson correlation with test.","correlacao pearson teste",CS("par","cs_tabs_par","pc"),"parametric-4.-correlation"),
    E("Regression",paste0(OP,B,"Classic Statistics"),"Linear regression.","regressao linear lm",CS("par","cs_tabs_par","rg"),"parametric-5.-regression"),
    E("GLM",paste0(OP,B,"Classic Statistics"),"Generalized linear models.","modelo linear generalizado poisson binomial glm",CS("par","cs_tabs_par","gl"),"parametric-6.-glm"),
    E("Mixed models",paste0(OP,B,"Classic Statistics"),"Linear mixed models and GLMM with random factors.",
      "modelo misto mixed model lme glmm efeito aleatorio random effect intercepto aleatorio pseudorreplicacao medidas repetidas",CS("par","cs_tabs_par","mm"),"parametric-7.-mixed-models"),
    E("GAM",paste0(OP,B,"Classic Statistics"),"Generalized additive models: smooth responses along gradients.",
      "modelo aditivo generalizado gam mgcv suavizacao spline curva nao linear gradiente tweedie",CS("par","cs_tabs_par","gm"),"parametric-8.-gam"),
    E("Compare models (AIC)",paste0(OP,B,"Classic Statistics"),"Rank saved regression, GLM, mixed and GAM models by AICc, AIC or BIC.",
      "comparar modelos comparacao selecao de modelos model selection aic aicc bic akaike pesos weights",CS("par","cs_tabs_par","cm"),"parametric-9.-compare-models"),
    E("Mann-Whitney / Wilcoxon",paste0(OP,B,"Classic Statistics"),"Non-parametric tests for two groups or one group against a reference value.","nao parametrico wilcoxon mann whitney u uma amostra one-sample sinal",CS("np","cs_tabs_np","nt"),"non-parametric-tests"),
    E("Kruskal-Wallis / Friedman",paste0(OP,B,"Classic Statistics"),"Non-parametric tests for several groups, with Dunn post-hoc.","nao parametrico kruskal friedman dunn post-hoc",CS("np","cs_tabs_np","nk"),"non-parametric-tests"),
    E("Rank correlation",paste0(OP,B,"Classic Statistics"),"Spearman and Kendall correlation tests.","spearman kendall postos",CS("np","cs_tabs_np","nc"),"non-parametric-tests"),
    E("Contingency tables",paste0(OP,B,"Classic Statistics"),"Chi-square and Fisher exact tests.","qui-quadrado chi-square fisher exato tabela de contingencia",CS("np","cs_tabs_np","ct"),"non-parametric-tests"),
    E("PERMANOVA",paste0(OP,B,"Classic Statistics"),"Permutational multivariate ANOVA, with PERMDISP.",
      "permdisp adonis multivariada anova multivariate dispersion manova",CS("mv","cs_tabs_mv","pm"),"multivariate-1.-permanova"),
    E("ANOSIM",paste0(OP,B,"Classic Statistics"),"Analysis of similarities.","similaridade anosim",CS("mv","cs_tabs_mv","ao"),"multivariate-2.-anosim"),
    E("Mantel test",paste0(OP,B,"Classic Statistics"),"Correlation between two distance matrices.","mantel matrizes distancia",CS("mv","cs_tabs_mv","mt"),"multivariate-3.-mantel"),
    E("Datalist manager",OP,"See all the Datalists and their attributes as a tree.","gerenciar arvore tree overview",OPT(16),"datalist-manager"),
    E("Delete Datalist",OP,"Delete one or more Datalists.","apagar excluir remover datalist",OPT(17),"delete-datalist"),

    # ---- Data Bank -------------------------------------------------------------------------
    E("Data Bank","Data Bank","View the attributes, models and comments of each Datalist.","banco de dados tabela planilha ver dados view data",
      list(M("menu_upload")),"data-bank"),
    E("Supervised models (Data Bank)","Data Bank","Saved supervised models of a Datalist.","modelos salvos saved models",list(M("menu_upload")),"data-bank-models"),
    E("Comments","Data Bank","Notes attached to a Datalist.","comentarios notas anotacoes",list(M("menu_upload")),"data-bank-comments"),

    # ---- Descriptive tools ------------------------------------------------------------------
    E("Summaries",DT,"Overview of a Datalist: sizes, variables, factors and time.","resumo summary estatisticas descritivas overview",DESC("tab1"),"desc-summaries"),
    E("Boxplot",DT,"Box and violin plots by factor.","boxplot violino violin caixa",DESC("tab2"),"desc-boxplot"),
    E("Ridges",DT,"Ridgeline density plots.","ridgeline densidade density",DESC("tab3"),"desc-ridges"),
    E("Pair plot",DT,"Scatterplot matrix with correlations.","ggpairs pares matriz de dispersao scatterplot matrix",DESC("tab4"),"desc-pair-plot"),
    E("Correlation plot",DT,"Correlation matrix as a heatmap (Pearson, Spearman, Kendall).","correlacao matriz heatmap corrplot pearson spearman kendall",DESC("tab5"),"desc-correlation-plot"),
    E("MDS (nMDS)",DT,"Non-metric multidimensional scaling.","nmds ordenacao ordination escalonamento multidimensional bray-curtis stress metamds",DESC("tab6"),"desc-mds"),
    E("envfit (fitted vectors)",paste0(DT,B,"MDS"),"Fit environmental variables onto an MDS as arrows.","vetores ambientais environmental vectors envfit fit",DESC("tab6"),"desc-mds"),
    E("PCA",DT,"Principal component analysis.","componentes principais principal components ordenacao ordination biplot loadings",DESC("tab7"),"desc-pca"),
    E("RDA",DT,"Redundancy analysis: response variables constrained by explanatory variables.",
      "redundancia redundancy constrained ordination ordenacao restrita canonica canonical",DESC("tab8"),"desc-rda"),
    E("dbRDA",paste0(DT,B,"RDA"),"Distance-based RDA (Bray-Curtis or other distances).",
      "distance-based db-rda capscale pcoa bray-curtis constrained ordenacao restrita",c(DESC("tab8"),list(PK("module_desctools-rda-rda_method","dbrda"))),"desc-rda"),
    E("segRDA",DT,"Split moving window and piecewise RDA: breakpoints along a gradient.",
      "smw split moving window descontinuidade breakpoints pwrda piecewise quebras gradiente",DESC("tab9"),"desc-segrda"),
    E("CCA",DT,"Canonical correspondence analysis: constrained ordination with unimodal responses.",
      "correspondencia canonica canonical correspondence constrained unimodal qui-quadrado chi-square ordenacao restrita",DESC("tab_cca"),"desc-cca"),
    E("Temporal Descriptives",DT,"Time series, period summaries, autocorrelation, periodogram, cross-correlation, trend, decomposition and change.",
      "serie temporal time series tempo temporal",DESC("tab10"),"desc-temporal-descriptives"),
    E("Period summary",paste0(DT,B,"Temporal Descriptives"),"Box plots by month, year or season.","mensal anual sazonal estacao month year season",TEMP("period"),"desc-temporal-descriptives"),
    E("Autocorrelation (ACF)",paste0(DT,B,"Temporal Descriptives"),"Autocorrelation function of a series.","acf autocorrelacao temporal",TEMP("acf"),"desc-temporal-descriptives"),
    E("Periodogram (spectral analysis)",paste0(DT,B,"Temporal Descriptives"),"Dominant cycles of a series: spectrum by period (spec.pgram).",
      "periodograma espectro spectrum spectral analysis analise espectral fourier ciclos cycles periodicidade periodicity frequencia frequency spec.pgram",TEMP("spec"),"desc-temporal-descriptives"),
    E("Cross-correlation (CCF)",paste0(DT,B,"Temporal Descriptives"),"Lagged correlation between a variable and a reference.",
      "ccf correlacao cruzada defasagem lag atraso lead lagged",TEMP("ccf"),"desc-temporal-descriptives"),
    E("Trend (Mann-Kendall, Sen)",paste0(DT,B,"Temporal Descriptives"),"Linear trend, Mann-Kendall test and Sen's slope.",
      "tendencia mann-kendall sen slope inclinacao trend",TEMP("trend"),"desc-temporal-descriptives"),
    E("Seasonal decomposition (STL)",paste0(DT,B,"Temporal Descriptives"),"Trend + seasonal + remainder.","decomposicao sazonal sazonalidade seasonality stl",TEMP("decomp"),"desc-temporal-descriptives"),
    E("Change between time steps",paste0(DT,B,"Temporal Descriptives"),"Change and percent change from one time step to the next.","mudanca variacao diferenca change",TEMP("change"),"desc-temporal-descriptives"),
    E("Scatter plot",DT,"Scatter plot with regression fits and correlation tests.","dispersao regressao loess fit ajuste curva",DESC("tab11"),"desc-scatter-plot"),
    E("Histogram",DT,"Histograms, density and normal curves, Shapiro-Wilk test.","histograma densidade normalidade shapiro distribuicao",DESC("tab12"),"desc-histogram"),

    # ---- Biodiversity -----------------------------------------------------------------------
    E("Diversity indices",BT,"Richness, Shannon, Simpson, Pielou, Margalef, Chao1, Fisher...",
      "diversidade riqueza richness shannon simpson pielou equitabilidade evenness margalef chao1 fisher berger-parker dominancia",
      BIO("1. Diversity indices"),"bio-diversity-indices"),
    E("Niche analysis (OMI)",BT,"Outlying mean index niche analysis.","nicho omi outlying mean index",BIO("tab_omi"),"bio-niche-analysis"),
    E("SIMPER",BT,"Similarity percentages: species that discriminate groups.","simper especies discriminantes similaridade contribution",BIO("tab_simper"),"bio-simper-analysis"),
    E("Indicator species (IndVal)",BT,"Indicator species analysis.","especies indicadoras indval indicspecies",BIO("tab_isp"),"bio-indicator-species-analysis"),

    # ---- Spatial Tools ----------------------------------------------------------------------
    E("Circles map",ST,"Map with circles proportional to the values.","mapa bolhas bubbles circulos",SP("circles"),"circles"),
    E("Pies map",ST,"Map with pie charts of several variables.","mapa pizza pie graficos de pizza",SP("pies"),"pies"),
    E("Scatter3D",ST,"3D scatter of the observations.","3d dispersao tridimensional",SP("scatter3d"),"scatter3d"),
    E("Raster map",ST,"Map a variable as a raster grid.","raster grade grid mapa",SP("raster"),"raster"),
    E("Interpolation",ST,"Kriging, IDW, KNN, SVM or Gaussian process interpolation.",
      "interpolacao interpolation krigagem kriging idw knn svm gaussian process variograma variogram superficie",SP("interp"),"spatial-interpolation"),
    E("Kriging",paste0(ST,B,"Interpolation"),"Ordinary kriging with a fitted variogram and its prediction standard error map.",
      "krigagem krige variograma variogram erro padrao standard error incerteza uncertainty gstat",SP("interp"),"kriging"),
    E("IDW",paste0(ST,B,"Interpolation"),"Inverse distance weighting.","inverso da distancia inverse distance",SP("interp"),"idw"),
    E("Spatial autocorrelation",ST,"Moran's I, LISA, correlogram and semivariogram.","autocorrelacao espacial moran geary",SP("autocorr"),"spatial-autocorrelation"),
    E("Global Moran's I",paste0(ST,B,"Autocorrelation"),"Global spatial autocorrelation test.","moran i global",AC("global"),"global-morans-i"),
    E("Local Moran (LISA)",paste0(ST,B,"Autocorrelation"),"Local clusters and outliers.","lisa hotspots hot spots local clusters",AC("local"),"local-moran-lisa"),
    E("Correlogram",paste0(ST,B,"Autocorrelation"),"Autocorrelation by distance class.","correlograma distancia",AC("correlogram"),"correlogram"),
    E("Semivariogram",paste0(ST,B,"Autocorrelation"),"Empirical semivariogram with model fit.","semivariograma variograma sill nugget range",AC("variogram"),"semivariogram"),
    E("Surface (3D)",ST,"3D surface of a saved raster.","superficie 3d surface",SP("surface"),"surface-3d"),
    E("Stack (3D)",ST,"Stack of rasters in 3D.","empilhar stack camadas layers 3d",SP("stack"),"stack-3d"),

    # ---- Unsupervised -----------------------------------------------------------------------
    E("Self-Organizing Maps (SOM)",UA,"Train a Kohonen self-organizing map.","som kohonen mapas auto-organizaveis redes neurais neural",SOM("som_tab1"),"self-organizing-maps"),
    E("SOM results",paste0(UA,B,"SOM"),"Training changes, counts, BMUs, codebook and network plots.","bmu codebook neuronios quality qualidade",SOM("som_tab2"),"som_results"),
    E("SOM predict",paste0(UA,B,"SOM"),"Map new data onto a trained SOM.","prever projetar new data",SOM("som_tab3"),"som-predict"),
    E("Hierarchical Clustering",UA,"Dendrogram from a distance matrix (hclust, agnes, diana).","agrupamento hierarquico cluster dendrograma ward average complete",HC("tab1"),"hierarchical-clustering"),
    E("Scree plot (elbow)",paste0(UA,B,"Hierarchical Clustering"),"Choose the number of clusters: elbow, SMW.","cotovelo numero de grupos number of clusters scree",HC("tab2"),"hc-scree-plot"),
    E("Gap statistic",paste0(UA,B,"Hierarchical Clustering"),"Number of clusters by the gap statistic.","gap numero de grupos",HCS("gap_stat"),"hc-gap-statistic"),
    E("Silhouette",paste0(UA,B,"Hierarchical Clustering"),"Silhouette widths for the number of clusters.","silhueta silhouette",HCS("silhouette"),"hc-silhouette"),
    E("VAT",paste0(UA,B,"Hierarchical Clustering"),"Visual assessment of cluster tendency.","vat tendencia de agrupamento",HCS("vat"),"hc-vat"),
    E("Cluster stability",paste0(UA,B,"Hierarchical Clustering"),"Bootstrap stability of the clusters.","estabilidade bootstrap jaccard",HCS("stability"),"hc-stability"),
    E("Consensus clustering",paste0(UA,B,"Hierarchical Clustering"),"Consensus of the cluster assignments.","consenso",HCS("consensus"),"hc-consensus"),
    E("Cut dendrogram",paste0(UA,B,"Hierarchical Clustering"),"Cut the tree into groups and save them as a factor.","cortar grupos cut tree salvar grupos",HC("tab3"),"hc-cut-dendrogram"),
    E("K-means",UA,"K-means clustering.","kmeans k-medias agrupamento particionamento",KM("kmeans_tab1"),"k-means"),
    E("Optimal number of clusters (K-means)",paste0(UA,B,"K-means"),"Elbow and other criteria for k.","numero de grupos k otimo",KM("kmeans_tab2"),"kmeans-optimal-number-of-clusters"),
    E("DBSCAN / HDBSCAN",UA,"Density-based clustering, with noise points.","densidade density hdbscan ruido noise eps",DB("tab1"),"density-based-clustering"),
    E("DBSCAN results",paste0(UA,B,"DBSCAN"),"Clusters, condensed tree and dendrogram.","resultados clusters condensed tree",DB("tab2"),"dbscan-results"),

    # ---- Supervised -------------------------------------------------------------------------
    E("Train a supervised model",SA,"Choose the model, tuning and validation, and train it.",
      "treinar train modelo machine learning aprendizado de maquina random forest rf svm gbm glm knn naive bayes neural network redes neurais xyf cforest rpart arvore lda linear discriminant analysis analise discriminante gam generalized additive model modelo aditivo generalizado splines",
      SL("tab1"),"supervised-algorithms"),
    E("Validation (cross-validation)",paste0(SA,B,"Training"),"k-fold, LOOCV, bootstrap, spatial, temporal and spatiotemporal block CV.",
      "validacao cruzada cross-validation cv k-fold loocv bootstrap blocos espaciais spatial block temporal block prequential spatiotemporal",
      SL("tab1"),"validation"),
    E("Tuning",paste0(SA,B,"Training"),"Grid or random search of the model parameters.","hiperparametros hyperparameters tunelength grid search busca",SL("tab1"),"tuning"),
    E("Feature selection (rfGA)",paste0(SA,B,"Training"),"Genetic algorithm with random forests.","selecao de variaveis genetic algorithm ga",SL("tab1"),"feature-selection-with-rfga"),
    E("Model results",SA,"Summary, performance, importance and partial dependence of the trained model.","resultados results",SL("tab2"),"results-3"),
    E("Performance",paste0(SA,B,"Results"),"Resampling metrics (RMSE, R2, accuracy, kappa).","desempenho metricas metrics rmse r2 mae accuracy acuracia kappa",RES("t2"),"performance"),
    E("Performance by fold",paste0(SA,B,"Results",B,"Performance"),"How the metrics vary among validation folds.","folds dobras estabilidade",PERF("fold"),"performance"),
    E("Performance by observation",paste0(SA,B,"Results",B,"Performance"),"Error of each training observation.","erro por observacao residuos residuals",PERF("observation"),"performance"),
    E("Performance by horizon",paste0(SA,B,"Results",B,"Performance"),"Error by forecast horizon, against persistence and climatology baselines (MASE, skill).",
      "horizonte forecast previsao baseline persistencia persistence climatologia climatology mase skill naive",PERF("horizon"),"performance-by-horizon"),
    E("Confusion matrix",paste0(SA,B,"Results"),"Classification errors by class.","matriz de confusao classificacao erros",RES("t3"),"confusion-matrix"),
    E("Variable importance",paste0(SA,B,"Results"),"Importance of the predictors.","importancia variaveis importance shap permutation",RES("t4"),"importance"),
    E("Partial dependence",paste0(SA,B,"Results"),"Effect of each predictor on the prediction.","dependencia parcial pdp efeito ice",RES("t7"),"partial-dependence"),
    E("Predict",SA,"Predict new data with a trained model.","prever predicao previsao new data novos dados",SL("tab3"),"predict"),
    E("Compare Models","Compare Models","Compare the resampling performance of several models.","comparar modelos resamples boxplot pairwise",list(M("menu_compare")),"compare-models")
  )
  idx
}

# id of each entry (position), used for "recent"
imesc_search_json<-function(){
  idx<-imesc_search_index()
  for(i in seq_along(idx)) idx[[i]]$id<-i
  jsonlite::toJSON(idx,auto_unbox=TRUE)
}

# box placed in the sidebar, below the menu; the script and the index go with it
imesc_search_ui<-function(){
  tagList(
    tags$div(class="imesc-search-side",id="imesc_search_box",
             tags$i(class="fas fa-search imesc-search-icon"),
             tags$input(id="imesc_search_input",type="text",autocomplete="off",spellcheck="false",
                        placeholder="Search tools\u2026",`aria-label`="Search iMESc tools"),
             tags$span(class="imesc-search-kbd","Ctrl K")),
    tags$script(HTML(paste0("window.imescSearchIndex=",imesc_search_json(),";"))),
    includeScript("inst/www/imesc_search.js")
  )
}
