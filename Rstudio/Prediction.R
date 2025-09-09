suppressPackageStartupMessages({
  library(tidyverse)
  library(rsample)
  library(pROC)
  library(randomForest)
  library(purrr)
  library(tibble)
})
options(warn = -1, readr.show_progress = FALSE)

build_xy <- function(in_path,
                     min_sites = 40, min_presences = 15, min_absences = 15) {
  raw <- read_csv(in_path, show_col_types = FALSE) %>%
    mutate(
      species_name = as.character(species_name),
      wb_upper     = as.character(wb_upper),
      Pollutants   = as.character(Pollutants)
    ) %>%
    filter(!is.na(wb_upper), wb_upper != "",
           !is.na(species_name), species_name != "")
  
  site_poll_long <- raw %>%
    filter(!is.na(Pollutants)) %>%
    separate_rows(Pollutants, sep = ",\\s*") %>%
    filter(Pollutants != "") %>%
    distinct(wb_upper, Pollutants)
  
  X_tbl <- site_poll_long %>%
    mutate(val = 1L) %>%
    pivot_wider(names_from = Pollutants, values_from = val, values_fill = 0) %>%
    arrange(wb_upper)
  
  Y_tbl <- raw %>%
    distinct(wb_upper, species_name) %>%
    mutate(val = 1L) %>%
    pivot_wider(names_from = species_name, values_from = val, values_fill = 0) %>%
    arrange(wb_upper)
  
  sites <- intersect(X_tbl$wb_upper, Y_tbl$wb_upper)
  X_tbl <- X_tbl %>% filter(wb_upper %in% sites) %>% arrange(wb_upper)
  Y_tbl <- Y_tbl %>% filter(wb_upper %in% sites) %>% arrange(wb_upper)
  stopifnot(identical(X_tbl$wb_upper, Y_tbl$wb_upper))
  
  X <- X_tbl %>% column_to_rownames("wb_upper") %>% as.data.frame()
  Y <- Y_tbl
  
  # drop all-zero pollutant columns
  if (ncol(X) > 0) {
    keep_cols <- which(colSums(X) > 0)
    if (length(keep_cols) < ncol(X)) X <- X[, keep_cols, drop = FALSE]
  }
  
  species_cols <- setdiff(colnames(Y), "wb_upper")
  eligible <- species_cols[vapply(species_cols, function(sp){
    y <- Y[[sp]]
    length(y) >= min_sites && sum(y == 1) >= min_presences && sum(y == 0) >= min_absences
  }, logical(1))]
  
  if (!length(eligible)) stop("No species meet thresholds.")
  list(X = X, Y = Y, eligible = eligible, raw = raw)
}

safe_auc <- function(y, p){
  r <- tryCatch(pROC::roc(y, p, quiet = TRUE), error = function(e) NULL)
  if (is.null(r)) return(list(auc = NA_real_, thr = 0.5))
  thr <- tryCatch(
    as.numeric(pROC::coords(r, "youden", ret = "threshold", transpose = TRUE)),
    error = function(e) 0.5
  )
  list(auc = as.numeric(pROC::auc(r)), thr = thr)
}

metrics_row <- function(y, p, thr, model, cut, auc, ntr, nte, prev, sp){
  cls <- as.integer(p >= thr)
  tp <- sum(cls == 1 & y == 1); tn <- sum(cls == 0 & y == 0)
  fp <- sum(cls == 1 & y == 0); fn <- sum(cls == 0 & y == 1)
  list(
    m  = tibble(
      AUC = auc,
      Accuracy = (tp + tn) / length(y),
      Sensitivity = ifelse(tp + fn > 0, tp / (tp + fn), NA_real_),
      Specificity = ifelse(tn + fp > 0, tn / (tn + fp), NA_real_),
      Model = model, Cut = cut, Threshold = thr,
      Species = sp, N_train = ntr, N_test = nte, Prevalence_Train = prev
    ),
    cm = tibble(Species = sp, Model = model, Cut = cut, TP = tp, TN = tn, FP = fp, FN = fn)
  )
}

fit_one_species <- function(sp, X, Y, test_prop = 0.25, seed = 42){
  set.seed(seed)
  dat <- X %>% as_tibble(rownames = "wb_upper") %>%
    left_join(Y %>% select(wb_upper, all_of(sp)), by = "wb_upper") %>%
    rename(y = all_of(sp)) %>% filter(!is.na(y))
  
  split <- rsample::initial_split(dat, prop = 1 - test_prop, strata = y)
  tr <- rsample::training(split); te <- rsample::testing(split)
  x_tr <- tr %>% select(-wb_upper, -y); y_tr <- tr$y
  x_te <- te %>% select(-wb_upper, -y); y_te <- te$y
  
  if (ncol(x_tr) > 0) {
    const_cols <- names(which(vapply(x_tr, function(v) length(unique(v)) == 1, logical(1))))
    if (length(const_cols)) x_tr <- x_tr %>% select(-all_of(const_cols))
    x_te <- x_te %>% select(any_of(names(x_tr)))
    miss <- setdiff(names(x_tr), names(x_te)); if (length(miss)) x_te[miss] <- 0L
  }
  
  logit <- NULL
  if (ncol(x_tr) > 0) {
    logit <- tryCatch(glm(y ~ ., data = bind_cols(y = y_tr, x_tr), family = binomial()),
                      error = function(e) NULL)
  }
  p_glm_tr <- if (!is.null(logit)) as.numeric(predict(logit, newdata = x_tr, type = "response")) else rep(mean(y_tr), nrow(x_tr))
  p_glm_te <- if (!is.null(logit)) as.numeric(predict(logit, newdata = x_te, type = "response")) else rep(mean(y_tr), nrow(x_te))
  
  # choose threshold on TRAIN only
  a_glm_tr <- if (length(unique(y_tr)) > 1) safe_auc(y_tr, p_glm_tr) else list(auc = NA_real_, thr = 0.5)
  thr_glm  <- ifelse(is.na(a_glm_tr$thr), 0.5, a_glm_tr$thr)
  a_glm_te <- if (length(unique(y_te)) > 1) safe_auc(y_te, p_glm_te) else list(auc = NA_real_, thr = 0.5)
  
  if (length(unique(y_tr)) < 2 || ncol(x_tr) == 0) {
    # degenerate case: no predictors or single-class train
    p_rf_te <- rep(mean(y_tr), nrow(x_te))
    a_rf_te <- if (length(unique(y_te)) > 1) safe_auc(y_te, p_rf_te) else list(auc = NA_real_, thr = 0.5)
    thr_rf  <- 0.5
    imp_df  <- tibble(Predictor = character(), IncMSE = numeric(), Species = sp)
  } else {
    tab <- table(y_tr); n_min <- min(tab)
    rf <- randomForest(x = x_tr, y = factor(y_tr), ntree = 500, importance = TRUE,
                       sampsize = c(`0` = n_min, `1` = n_min))
    p_rf_te <- as.numeric(predict(rf, x_te, type = "prob")[, "1"])
    
    p_rf_oob <- rf$votes[, "1"]
    a_rf_oob <- safe_auc(y_tr, p_rf_oob)
    thr_rf   <- ifelse(is.na(a_rf_oob$thr), 0.5, a_rf_oob$thr)
    
    a_rf_te <- if (length(unique(y_te)) > 1) safe_auc(y_te, p_rf_te) else list(auc = NA_real_, thr = 0.5)
    
    imp <- importance(rf, type = 1)
    imp_df <- tibble(Predictor = rownames(imp), IncMSE = as.numeric(imp[, 1]), Species = sp) %>%
      arrange(desc(IncMSE))
  }
  
  m1 <- metrics_row(y_te, p_glm_te, 0.5,      "Logistic",     "0.5",        a_glm_te$auc, nrow(tr), nrow(te), mean(y_tr==1), sp)
  m2 <- metrics_row(y_te, p_glm_te, thr_glm,  "Logistic",     "Youden(TR)", a_glm_te$auc, nrow(tr), nrow(te), mean(y_tr==1), sp)
  m3 <- metrics_row(y_te, p_rf_te,  0.5,      "RandomForest", "0.5",        a_rf_te$auc,  nrow(tr), nrow(te), mean(y_tr==1), sp)
  m4 <- metrics_row(y_te, p_rf_te,  thr_rf,   "RandomForest", "Youden(OOB)",a_rf_te$auc,  nrow(tr), nrow(te), mean(y_tr==1), sp)
  
  list(
    metrics       = bind_rows(m1$m, m2$m, m3$m, m4$m),
    rf_importance = imp_df,
    conf_mat      = bind_rows(m1$cm, m2$cm, m3$cm, m4$cm)
  )
}













run_pipeline <- function(
    in_path  = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv",
    out_dir  = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents",
    test_prop = 0.25, seed = 42
){
  ds <- build_xy(in_path)
  X <- ds$X; Y <- ds$Y; eligible <- ds$eligible
  
  set.seed(seed)
  res <- map(eligible, fit_one_species, X = X, Y = Y, test_prop = test_prop, seed = seed)
  
  metrics_all    <- bind_rows(map(res, "metrics"))
  importance_all <- bind_rows(map(res, "rf_importance"))
  confusion_all  <- bind_rows(map(res, "conf_mat"))
  
  suppressMessages({
    write_csv(metrics_all,    file.path(out_dir, "predict_occurrence_metrics.csv"))
    write_csv(importance_all, file.path(out_dir, "predict_occurrence_rf_importance.csv"))
    write_csv(confusion_all,  file.path(out_dir, "predict_occurrence_confusion.csv"))
  })
  
  # Return objects so you can predict later
  list(metrics = metrics_all, importance = importance_all, confusion = confusion_all,
       X = X, Y = Y, eligible = eligible, raw = ds$raw)
}

make_new_site <- function(present, X_cols_df) {
  present_l <- tolower(trimws(present))
  xnames    <- colnames(X_cols_df)
  xnames_l  <- tolower(xnames)
  row <- rep.int(0L, length(xnames))
  hit <- match(present_l, xnames_l, nomatch = 0); hit <- hit[hit > 0]
  if (length(hit)) row[hit] <- 1L
  new_df <- as.data.frame(t(row)); names(new_df) <- xnames; new_df
}

predict_for_pollutants <- function(lake_pollutants, ds, seed = 42) {
  set.seed(seed)
  X <- ds$X; Y <- ds$Y; eligible <- ds$eligible
  new_site <- make_new_site(lake_pollutants, X)
  
  out <- vector("list", length(eligible))
  for (i in seq_along(eligible)) {
    sp <- eligible[i]; y <- Y[[sp]]
    if (length(unique(y)) < 2) {
      out[[i]] <- tibble(Species = sp, Prob = NA_real_, Prevalence = mean(y==1))
      next
    }
    tab <- table(y); n_min <- min(tab)
    rf <- randomForest::randomForest(
      x = X, y = factor(y),
      ntree = 500, importance = FALSE,
      sampsize = c(`0` = n_min, `1` = n_min)
    )
    p <- as.numeric(predict(rf, new_site, type = "prob")[, "1"])
    out[[i]] <- tibble(Species = sp, Prob = p, Prevalence = mean(y==1))
  }
  bind_rows(out) %>% arrange(desc(Prob))
}

predict_for_waterbody <- function(wb_name,
                                  in_path = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv",
                                  ds = NULL, seed = 42) {
  if (is.null(ds)) ds <- run_pipeline(in_path = in_path)  # build & train if needed
  raw <- ds$raw
  pol <- raw %>%
    filter(tolower(wb_upper) == tolower(wb_name), !is.na(Pollutants), Pollutants != "") %>%
    pull(Pollutants)
  if (!length(pol)) stop("No pollutants found for that waterbody name.")
  lake_pollutants <- unique(unlist(str_split(pol, ",\\s*")))
  predict_for_pollutants(lake_pollutants, ds, seed = seed)
}






 res <- run_pipeline()  # trains/evaluates and returns X,Y,eligible + writes CSVs
 lake_pollutants <- c("high-density polyethylene", "low-density polyethylene", "PAH")
 lake_probs <- predict_for_pollutants(lake_pollutants, res)
 head(lake_probs, 15)
 subset(lake_probs, Prob >= 0.5)





 
 library(ggplot2)
 library(dplyr)
 
 ggplot(lake_probs %>% arrange(desc(Prob)) %>% slice_head(n = 15),
        aes(x = Prob, y = reorder(Species, Prob))) +
   geom_col(fill = "steelblue") +
   geom_vline(xintercept = 0.5, linetype = "dashed", color = "red") +
   labs(
     title = "Predicted Occurrence under Given Pollutant Scenario",
     x = "Predicted Probability",
     y = "Species"
   ) +
   theme_minimal()
 
 
 
 res <- run_pipeline()  # trains/evaluates and returns X,Y,eligible + writes CSVs
 lake_pollutants <- c("Copper", "Zinc", "Lead", "Mercury")
 lake_probs <- predict_for_pollutants(lake_pollutants, res)
 head(lake_probs, 15)
 subset(lake_probs, Prob >= 0.5)
 
 
 
 
 
 res <- run_pipeline()  # trains/evaluates and returns X,Y,eligible + writes CSVs
 lake_pollutants <- c("Pesticides_E_to_L", "Pesticides_S_to_Z", "Copper", "Zinc")
 lake_probs <- predict_for_pollutants(lake_pollutants, res)
 head(lake_probs, 15)
 subset(lake_probs, Prob >= 0.5)
 
 
 
 
 
 
 
 
 
 
 
 
 
 
 
 suppressPackageStartupMessages({
   library(ggplot2)
   library(dplyr)
 })
 
 res <- run_pipeline()
 
 # Define scenarios
 scenarios <- list(
   "1" = c("high-density polyethylene", "low-density polyethylene", "PAH"),
   "2" = c("Copper", "Zinc", "Lead", "Mercury"),
   "3" = c("Pesticides_E_to_L", "Pesticides_S_to_Z", "Copper", "Zinc")
 )
 
 get_top <- function(label, pollutants, res, top_k = 15) {
   predict_for_pollutants(pollutants, res) %>%
     arrange(desc(Prob)) %>%
     slice_head(n = top_k) %>%
     mutate(Scenario = label)
 }
 
 plot_df <- bind_rows(
   get_top("1", scenarios[[1]], res),
   get_top("2", scenarios[[2]], res),
   get_top("3", scenarios[[3]], res)
 )
 
 ggplot(plot_df, aes(x = Prob, y = reorder(Species, Prob))) +
   geom_col(fill = "steelblue") +
   geom_vline(xintercept = 0.5, linetype = "dashed", color = "red") +
   facet_wrap(~ Scenario, scales = "free_y") +
   labs(
     title = "Predicted Occurrence under Three Pollutant Scenarios",
     subtitle = "Top-15 species per scenario with dashed 0.5 probability threshold",
     x = "Predicted Probability",
     y = "Species",
     caption = "Scenario 1: high-density polyethylene, low-density polyethylene, PAH\n
               Scenario 2: Copper, Zinc, Lead, Mercury\n
               Scenario 3: Pesticides_E_to_L, Pesticides_S_to_Z, Copper, Zinc"
   ) +
   theme_minimal(base_size = 13)
 
 
 
 
 p <- ggplot(plot_df, aes(x = Prob, y = reorder(Species, Prob))) +
   geom_col(fill = "steelblue") +
   geom_vline(xintercept = 0.5, linetype = "dashed", color = "red") +
   facet_wrap(~ Scenario, scales = "free_y") +
   labs(
     title = "Predicted Occurrence under Three Pollutant Scenarios",
     subtitle = "Top-15 species per scenario with dashed 0.5 probability threshold",
     x = "Predicted Probability",
     y = "Species",
     caption = "Scenario 1: high-density polyethylene, low-density polyethylene, PAH\n
               Scenario 2: Copper, Zinc, Lead, Mercury\n
               Scenario 3: Pesticides_E_to_L, Pesticides_S_to_Z, Copper, Zinc"
   ) +
   theme_minimal(base_size = 13)
 
 ggsave(
   filename = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/scenario_predictions.png",
   plot = p,
   width = 11, height = 6, dpi = 300
 )
 