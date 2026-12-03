# Help of the Supervised Algorithms module: the module overview (link next to the title) and one page per
# algorithm (tab "About the algorithm" of the model help). The figures are made by
# iMESc_help/source/figures_src/fig_sl_algorithms.R: every algorithm trained with caret on the same toy data;
# above it, a schematic of the algorithm (sl_schematic_captions).

sl_algorithms_help<-list(
  rf=list(
    name="Random Forest",
    how="Grows many decision trees, each on a bootstrap sample of the training observations, and at each split considers only a random subset of the predictors. The prediction is the majority vote of the trees (classification) or their mean (regression). Averaging many different trees removes most of the variance of a single tree.",
    params=c(mtry="number of predictors drawn at random as candidates at each split. Small values give more different trees; the classic defaults are sqrt(p) for classification and p/3 for regression."),
    figure="Each tree splits one predictor at a time, so the boundary is made of small steps; averaging many trees follows the curved boundary closely. The regression curve is a staircase with fine steps.",
    strengths=c("Works well with little tuning (only mtry); robust to outliers in X and to irrelevant predictors.",
                "Captures non-linear relations and interactions without specifying them.",
                "Out-of-bag error and variable importance come with the model."),
    cautions=c("Cannot extrapolate: predictions stay within the range of the training response.",
               "With correlated predictors, the importance is shared among them.",
               "The training accuracy is nearly perfect by construction; judge the model by the resampled or test performance.")),
  gbm=list(
    name="Stochastic Gradient Boosting",
    how="Adds small trees one at a time; each new tree is fitted to the errors (gradient of the loss) of the current model and added with a small weight (shrinkage). Each tree uses a random half of the observations (stochastic part). The model improves step by step on what is still badly predicted.",
    params=c(n.trees="number of trees (boosting iterations).",
             interaction.depth="number of splits of each tree: 1 gives an additive model, larger values allow interactions.",
             shrinkage="learning rate: the weight of each new tree. Smaller values need more trees but usually generalise better.",
             n.minobsinnode="minimum number of observations in a terminal node."),
    figure="Like other tree methods, the boundary and the regression curve are built from axis-parallel steps; with few, shallow trees the steps are coarser than in a random forest.",
    strengths=c("Often among the most accurate methods for tabular data.",
                "Handles non-linear relations, interactions and mixed predictor scales.",
                "Gives variable importance (relative influence)."),
    cautions=c("More parameters to tune; n.trees and shrinkage must be balanced.",
               "Can overfit with many deep trees and a large shrinkage: rely on the resampled error.",
               "Cannot extrapolate beyond the training range.")),
  cforest=list(
    name="Conditional Inference Random Forest",
    how="A random forest made of conditional inference trees: at each node, a permutation test chooses the predictor most associated with the response, and the split is made only if the association passes a criterion (with the caret defaults, a test statistic above qnorm(0.9) = 1.28, the mincriterion of party). This avoids the preference of ordinary trees for predictors with many possible split points. Each tree uses a bootstrap sample.",
    params=c(mtry="number of predictors drawn at random as candidates at each split."),
    figure="The boundary is similar to a random forest: a mosaic of steps following the curved classes.",
    strengths=c("Less biased variable selection and importance when predictors differ in scale or number of categories.",
                "Conditional importance is less inflated by correlated predictors."),
    cautions=c("Much slower than randomForest on large data.",
               "Same limits as other forests: no extrapolation; the training fit is optimistic.")),
  rpart=list(
    name="CART (classification and regression tree)",
    how="Splits the data recursively in two, each time choosing the predictor and the cut point that best separate the response (Gini index for classes, sum of squares for numbers). The tree is then pruned back by the complexity parameter. Each terminal node predicts its majority class or mean.",
    params=c(cp="complexity parameter: a split is kept only if it improves the fit by at least cp. Larger cp gives a smaller, simpler tree."),
    figure="A few rectangular regions: each split is a horizontal or vertical line, so a curved boundary is approximated coarsely. The regression curve is a staircase with few steps.",
    strengths=c("Easy to interpret: the tree can be read as a set of rules.",
                "Fast; no scaling needed; handles interactions."),
    cautions=c("A single tree is unstable: small changes in the data can change it completely.",
               "Usually less accurate than forests or boosting.")),
  evtree=list(
    name="Tree Models from Genetic Algorithms",
    how="Searches for the whole tree at once with an evolutionary algorithm (mutation, crossover and selection of candidate trees), instead of choosing the splits one by one. The search balances the fit and the size of the tree.",
    params=c(alpha="complexity penalty: larger values favour smaller trees."),
    figure="Like CART, the regions are rectangles, but the splits are chosen jointly, which can give a different (often more balanced) tree.",
    strengths=c("Interpretable single tree that can avoid the short-sighted splits of CART.",
                "Useful when a compact, readable model is wanted."),
    cautions=c("Stochastic and slow; results depend on the seed.",
               "Still a single tree: less accurate than ensembles; no model-specific importance.")),
  nb=list(
    name="Naive Bayes",
    how="Applies Bayes' theorem assuming that, within each class, the predictors are independent. For each class it estimates the distribution of each predictor (normal, or a kernel density), multiplies them with the class prior and assigns the class with the highest posterior probability.",
    params=c(fL="Laplace correction added to the counts (relevant for categorical predictors).",
             usekernel="TRUE: a kernel density estimate of each predictor; FALSE: a normal distribution.",
             adjust="bandwidth multiplier of the kernel density (larger = smoother)."),
    figure="The boundary is smooth but shaped by the per-variable densities: it cannot follow structures that depend on two predictors jointly, which is why it bends away from the moons at the edges. Classification only, so the regression panel is empty.",
    strengths=c("Very fast and works with few observations or many predictors.",
                "Gives class probabilities."),
    cautions=c("Classification only.",
               "The independence assumption is rarely true; probabilities can be badly calibrated with correlated predictors.")),
  knn=list(
    name="k-Nearest Neighbors",
    how="Stores the training data. To predict an observation, it finds the k training observations closest to it in the predictor space (Euclidean distance) and takes their majority class or mean response.",
    params=c(k="number of neighbours. Small k follows the data closely (flexible, noisy); large k averages more (smooth, may miss detail)."),
    figure="The boundary is irregular, following local groups of points; the regression curve is jagged because each prediction averages only nearby observations.",
    strengths=c("Simple and assumption-free; captures any shape of boundary with enough data.",
                "Only one parameter to tune."),
    cautions=c("Distances depend on the scale of the predictors: standardise them.",
               "Suffers with many predictors (all points become far apart) and with irrelevant predictors.",
               "Prediction is slow for large training sets; no model-specific importance.")),
  xyf=list(
    name="Supervised Self-Organizing Map (xyf)",
    how="A SOM with two layers trained together: the predictors (X) and the response (Y, coded as class indicators for classification). During training, the best-matching neuron of each observation is found with both layers, weighted by user.weights. A new observation is mapped with X only, and the prediction is the Y codebook of its neuron.",
    params=c(xdim="number of neurons along the x side of the grid.",
             ydim="number of neurons along the y side of the grid.",
             user.weights="weight of the Y layer in the distance used to find the best-matching neuron during training (the X layer gets 1 - user.weights).",
             topo="grid topology: hexagonal or rectangular."),
    figure="Each neuron predicts one value, so the boundary follows the cells of the map and the regression curve is a staircase with one step per neuron.",
    strengths=c("Gives, besides the prediction, a 2-D map of the data organised by both X and Y.",
                "Handles non-linear relations."),
    cautions=c("The resolution is limited by the number of neurons.",
               "Results depend on the seed and the grid; usually less accurate than forests or kernels.")),
  glm=list(
    name="Generalized Linear Model",
    how="Fits a linear combination of the predictors, linked to the response by a link function: identity for a numeric response (ordinary linear regression), logit for two classes (logistic regression). Coefficients are estimated by maximum likelihood.",
    params=c(),
    figure="A straight boundary and a straight regression line: the model cannot follow the moons or the sine wave unless non-linear terms are added as predictors.",
    strengths=c("Interpretable coefficients (effect and direction of each predictor).",
                "A good baseline: if a flexible model is not clearly better, prefer the linear one."),
    cautions=c("Classification only for two classes.",
               "Assumes linear (or link-linear) effects; sensitive to outliers and to strongly correlated predictors.")),
  gaussprRadial=list(
    name="Gaussian Process with a radial basis function kernel",
    how="Treats the response as a smooth random function of the predictors: observations close in X are assumed to have similar responses, with the similarity given by a radial (Gaussian) kernel. The prediction is a weighted combination of the training responses, the weights coming from the kernel.",
    params=c(sigma="inverse width of the kernel: larger sigma means similarity decays faster with distance (more local, wigglier fit)."),
    figure="A smooth curved boundary and a smooth regression curve that follows the sine wave.",
    strengths=c("Smooth, flexible fits with a single parameter.",
                "Works well on small and medium data sets."),
    cautions=c("Computation grows quickly with the number of observations.",
               "Predictors must be on comparable scales; no model-specific importance.")),
  svmLinear=list(
    name="Support Vector Machine with a linear kernel",
    how="Finds the straight boundary (hyperplane) with the widest margin between the classes; only the observations on or inside the margin (support vectors) define it. For regression it fits a line that ignores errors smaller than a tolerance.",
    params=c(C="cost of violating the margin. Small C: wide margin, more errors tolerated (smoother); large C: fewer training errors, narrower margin."),
    figure="A straight boundary and a straight regression line, like the linear model, but placed by the margin rather than by likelihood.",
    strengths=c("Robust and fast for many predictors (e.g. high-dimensional data).",
                "Only one parameter to tune."),
    cautions=c("Linear only: misses curved boundaries.",
               "Requires standardised predictors; no model-specific importance.")),
  svmRadial=list(
    name="Support Vector Machine with a radial basis function kernel",
    how="The SVM idea (widest margin, defined by the support vectors) applied in a transformed space given by a radial kernel, which turns curved boundaries in the original predictors into straight ones in the transformed space.",
    params=c(sigma="inverse width of the kernel: larger values give more local, wigglier boundaries.",
             C="cost of violating the margin: larger values fit the training data more closely."),
    figure="A smooth curved boundary following the moons, and a smooth regression curve.",
    strengths=c("Very flexible and often accurate for medium-sized data.",
                "Robust to outliers through the margin."),
    cautions=c("sigma and C interact; tune them together.",
               "Slow for large data; requires standardised predictors; no model-specific importance.")),
  svmRadialCost=list(
    name="Support Vector Machine with a radial kernel (cost only)",
    how="The same model as svmRadial, but sigma is estimated from the data (kernlab::sigest) and only C is tuned.",
    params=c(C="cost of violating the margin: larger values fit the training data more closely."),
    figure="Very similar to svmRadial: a smooth curved boundary and regression curve.",
    strengths=c("Faster tuning than svmRadial (one parameter).",
                "Usually close to the fully tuned radial SVM."),
    cautions=c("The automatic sigma may not be optimal.",
               "Requires standardised predictors; no model-specific importance.")),
  dnn=list(
    name="Stacked AutoEncoder Deep Neural Network",
    how="A network with up to three hidden layers. Each layer is first pre-trained as an autoencoder (learning to reconstruct its input), then the whole network is fine-tuned by back-propagation to predict the response. Dropout randomly switches units off during training to reduce overfitting.",
    params=c(layer1="number of units of the first hidden layer.",
             layer2="number of units of the second hidden layer (0 = not used).",
             layer3="number of units of the third hidden layer (0 = not used).",
             hidden_dropout="fraction of hidden units dropped during training.",
             visible_dropout="fraction of input units dropped during training."),
    figure="With the default caret settings (few training epochs) the network did not learn the toy data: a single class and a flat line. Deep networks need much more data and training than the other methods here.",
    strengths=c("Can learn complex, high-dimensional patterns when data are abundant."),
    cautions=c("Often fails to learn on small data sets, as in the figure; compare it with simpler models.",
               "Many parameters; results depend on the seed; no model-specific importance.")),
  avNNet=list(
    name="Model Averaged Neural Network",
    how="Trains several single-hidden-layer networks (nnet) with different random starting weights, optionally on bootstrap samples, and averages their predictions. Averaging reduces the dependence on the random start.",
    params=c(size="number of units in the hidden layer.",
             decay="weight decay: penalty on large weights (regularisation); larger values give smoother fits.",
             bag="TRUE: each network is trained on a bootstrap sample."),
    figure="A smooth curved boundary; the regression curve follows the main waves, smoothed by the averaging.",
    strengths=c("More stable than a single network.",
                "Flexible non-linear fits; variable importance from the weights."),
    cautions=c("Requires standardised predictors.",
               "size and decay must be tuned; slower than a single network.")),
  nnet=list(
    name="Neural Network (single hidden layer)",
    how="Each hidden unit computes a weighted sum of the predictors passed through a sigmoid function; the output combines the hidden units. The weights are fitted by optimisation from random starting values, with weight decay as regularisation.",
    params=c(size="number of units in the hidden layer (more units = more flexible).",
             decay="weight decay: penalty on large weights; larger values give smoother fits."),
    figure="With a few hidden units the boundary is made of a few smooth bends; the regression curve follows the waves with smooth plateaus.",
    strengths=c("Flexible non-linear model with only two parameters.",
                "Variable importance from the weights (Garson/Olden)."),
    cautions=c("Results depend on the random starting weights (fix the seed).",
               "Requires standardised predictors; can overfit with many units and little decay.")),
  pcaNNet=list(
    name="Neural Network with feature extraction (PCA)",
    how="First replaces the predictors by their principal components (keeping those that explain most of the variance), then fits a single-hidden-layer network to the components.",
    params=c(size="number of units in the hidden layer.",
             decay="weight decay: penalty on large weights."),
    figure="The classification boundary is similar to nnet. With a single predictor there are no components to extract, so the regression panel is not shown.",
    strengths=c("Useful with many correlated predictors: the PCA reduces them before the network.",
                "Faster and more stable network fitting."),
    cautions=c("The components are chosen without looking at the response: relevant low-variance predictors can be lost.",
               "Importance refers to components, not to the original predictors.")),
  monmlp=list(
    name="Monotone Multi-Layer Perceptron",
    how="A multi-layer perceptron fitted as an ensemble of networks started from different random weights, whose predictions are averaged. It can force the response to be monotone (only increasing) in chosen predictors; in iMESc no monotone constraint is set.",
    params=c(hidden1="number of units in the first hidden layer.",
             n.ensemble="number of networks in the ensemble."),
    figure="A smooth boundary and a smooth regression curve close to the true function.",
    strengths=c("Smooth, stable fits thanks to the ensemble.",
                "Monotone constraints can encode known relations (in R)."),
    cautions=c("Slow with large ensembles.",
               "Requires standardised predictors; no model-specific importance.")),
  mlpML=list(
    name="Multi-Layer Perceptron with up to three layers",
    how="A feed-forward network with one to three hidden layers (RSNNS package), trained by back-propagation.",
    params=c(layer1="number of units of the first hidden layer.",
             layer2="number of units of the second hidden layer (0 = not used).",
             layer3="number of units of the third hidden layer (0 = not used)."),
    figure="With the default caret settings the fit is close to linear on the toy data: the network underfits unless trained longer or with more units.",
    strengths=c("Allows deeper architectures than nnet."),
    cautions=c("Needs more data and training than single-layer networks; may underfit with the defaults, as in the figure.",
               "Requires standardised predictors; no model-specific importance."))
)

# schematic of each algorithm (inst/www/sl-schematics/<model>.png, made by
# iMESc_help/source/figures_src/fig_sl_schematics.py) and its caption
sl_schematic_captions<-c(
  rf="Random forest: each tree grows on a bootstrap sample, trying a random subset of predictors (mtry) at each split; the trees vote (classes) or are averaged (regression).",
  gbm="Boosting: small trees are added one at a time, each fitted to the current residuals of a random half of the data and scaled by the shrinkage, so the residuals shrink step by step.",
  cforest="Conditional inference forest: at each node a permutation test measures how each candidate predictor is associated with the response; the strongest one is split if it passes the criterion, and many such trees are combined.",
  rpart="CART: recursive binary splits divide the predictor space into rectangles, equivalent to a tree; pruning by cp keeps only the splits that improve the fit enough (chosen by cross-validated error).",
  evtree="Evolutionary tree: a population of whole trees is changed by mutation and crossover and selected by cost (error + \u03b1 \u00d7 size) until the best tree stops improving. Trees and costs are illustrative.",
  nb="Naive Bayes: one density per predictor and class, multiplied with the class prior to give the posterior; predictors are assumed independent within each class.",
  knn="k-nearest neighbours: a new observation takes the majority class (or mean response) of its k closest training observations; k = 1 and k = 7 can disagree.",
  xyf="Supervised SOM: X and Y layers share one grid; training finds the best-matching neuron with both layers, weighted (1 \u2212 w, w) by user.weights; prediction uses X only and reads the Y codebook.",
  glm="GLM: a linear predictor \u03b7 is turned into a probability by the logit link (two classes) or used directly as the prediction (identity link, regression).",
  gaussprRadial="Gaussian process: a radial kernel sets how similarity decays with distance; predictions combine nearby responses into a smooth function whose uncertainty grows away from the data (caret returns only the mean).",
  svmLinear="Linear SVM: the boundary with the widest margin, defined by the support vectors; C sets how many margin violations are tolerated; for regression, errors inside an \u03b5-tube are ignored.",
  svmRadial="Radial SVM: a kernel adds dimensions in which the classes become linearly separable; \u03c3 sets how local the boundary is and C how closely it fits the training data.",
  svmRadialCost="Radial SVM (cost only): the same model as svmRadial, but \u03c3 is estimated from the data (sigest) and kept fixed; only C is tuned.",
  dnn="Stacked autoencoder network: each hidden layer is first pre-trained to reconstruct its input, then the stacked layers and a new output layer are fine-tuned by back-propagation, with dropout.",
  avNNet="Model-averaged network: several single-hidden-layer networks from different random seeds (optionally on bootstrap samples) are averaged.",
  nnet="Neural network: inputs feed one layer of sigmoid hidden units, then the output; weight decay penalises large weights and smooths the fit.",
  pcaNNet="PCA + network: predictors are replaced by the principal components that reach 99% of the variance, and a single-hidden-layer network is fitted to them.",
  monmlp="Monotone MLP: an ensemble of networks from random starts is averaged; a monotone (only increasing) constraint is possible but not set in iMESc.",
  mlpML="Multi-layer perceptron: one to three hidden layers (layer1-layer3; 0 = unused), trained by back-propagation of the prediction error."
)

# models listed in the help picker: those offered in the Model selector (rfGA has its own section)
sl_help_models<-names(sl_algorithms_help)

sl_overview_help<-function(){
  div(style="line-height: 1.45;",
      p("Supervised algorithms learn to predict a response (Y) from predictors (X) using observations where both are known. When Y is a numeric variable the model is a ",strong("regression"),"; when Y is a factor (classes), a ",strong("classification"),". Training, tuning and resampling use the ",code("caret")," package (Kuhn, 2008)."),
      h4("The key idea: generalisation"),
      p("A model is useful if it predicts observations it has not seen. A flexible model can fit the training data almost perfectly and still predict badly (",strong("overfitting"),"); a rigid model misses real patterns (",strong("underfitting"),"). Each algorithm has ",strong("hyperparameters")," that set its flexibility, and they are chosen by ",strong("resampling"),": the model is fitted on part of the training data and evaluated on the part left out (e.g. k-fold cross-validation), and the setting with the best resampled performance is kept."),
      div(style="text-align: center; margin: 6px 0 14px 0;",
          tags$img(src="imesc_www/sl-overview.png",style="max-width: 100%; height: auto;"),
          p(em("k-nearest neighbours on a toy two-class problem. (a) The training error keeps decreasing as the model becomes more flexible (small k), while the cross-validated error has a minimum. (b-d) The decision regions of an overfitted, a well-tuned and an underfitted model."),style="font-size: 12px; color: #5f6b75; margin-top: 4px;")),
      h4("Workflow in iMESc"),
      tags$ul(
        tags$li(strong("Model setup:")," the Datalist of the predictors (X), the response (Y) and, optionally, a ",strong("Partition")," factor that keeps a test set apart from training."),
        tags$li(strong("1. Training:")," the algorithm (Model), the resampling scheme (including spatial and temporal block CV), the tuning grid and options; then ",em("Train"),". The help button next to the Library of the selected model explains that algorithm and gives its R documentation."),
        tags$li(strong("2. Results:")," resampled performance, confusion matrix (classification), variable and permutation importance, partial dependence and model-specific plots."),
        tags$li(strong("3. Predict:")," apply the model to the test partition or to new data. Compare Models (side menu) compares several trained models.")
      ),
      h4("Good practice"),
      tags$ul(
        tags$li("Judge a model by the resampled and the test performance, never by the training fit."),
        tags$li("Start with a simple baseline (glm, rpart) and a robust flexible model (rf); keep a more complex model only if it is clearly better."),
        tags$li("Standardise the predictors for distance-, kernel- and network-based models (knn, SVM, Gaussian process, neural networks)."),
        tags$li("With spatial or temporal data, nearby observations are not independent: use block cross-validation to avoid optimistic estimates.")
      ),
      p(style="font-size: 12px; color: #5f6b75;","Kuhn, M. (2008). Building predictive models in R using the caret package. ",em("Journal of Statistical Software"),", 28(5), 1-26. ",tags$a(href="https://doi.org/10.18637/jss.v028.i05",target="_blank","https://doi.org/10.18637/jss.v028.i05"))
  )
}

# page of one algorithm: model = caret method; params = model_parameters[[model]] (parameter, class,
# label); varimp = TRUE when caret has a model-specific importance
sl_algorithm_page<-function(model,params=NULL,varimp=FALSE,library=NULL){
  h<-sl_algorithms_help[[model]]
  if(is.null(h)) return(div(em("No description available for this model.")))
  par_items<-if(length(h$params)) lapply(names(h$params),function(p) tags$li(strong(p,":"),h$params[[p]])) else
    list(tags$li("No tuning parameters: the model is fitted once."))
  div(style="line-height: 1.45;",
      h4(h$name," ",tags$span(style="color: #5f6b75; font-size: 14px;",paste0("(",model,if(length(library)&&!identical(library,"NULL")) paste0("; package ",paste(library,collapse=", ")),")"))),
      p(h$how),
      if(model%in%names(sl_schematic_captions))
        div(style="text-align: center; margin: 6px 0 4px 0;",
            tags$img(src=paste0("imesc_www/sl-schematics/",model,".png"),style="max-width: 100%; height: auto;"),
            p(em(sl_schematic_captions[[model]]),style="font-size: 12px; color: #5f6b75; text-align: center; margin-top: 4px;")),
      h4("On the toy data"),
      div(style="text-align: center; margin: 6px 0 4px 0;",
          tags$img(src=paste0("imesc_www/sl-algorithms/",model,".png"),style="max-width: 100%; height: auto;")),
      p(em(h$figure," Toy data, the same for all algorithms (caret, 5-fold CV, tuneLength = 3, standardised predictors), so the figures can be compared."),style="font-size: 12px; color: #5f6b75; text-align: center;"),
      h4("Tuning parameters"),
      tags$ul(par_items),
      h4("Strengths"),
      tags$ul(lapply(h$strengths,tags$li)),
      h4("Watch out"),
      tags$ul(lapply(h$cautions,tags$li)),
      p(strong("Variable importance: "),
        if(isTRUE(varimp)) "the model has its own importance measure (Use Model in 2.4.1)." else
          "no model-specific measure; 2.4.1 uses a model-independent measure, and the permutation importance (2.4.2) works for any model.")
  )
}
