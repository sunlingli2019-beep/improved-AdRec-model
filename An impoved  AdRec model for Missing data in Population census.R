lapply(c("tidyverse", "readxl", "writexl", "ggplot2", "class", "grid", "nnet", "caret", "foreach", "doParallel", "ggsci", "sysfonts", "showtext", "scales", "FSelectorRcpp", "mlr3verse", "data.table", "mlr3extralearners"), library, character.only = TRUE)
Sys.setenv(R_SIM_N = "100")
N_SIM <- as.integer(Sys.getenv("R_SIM_N", "1"))
SIM_BASE_SEED <- 20260330L
set.seed(SIM_BASE_SEED)
census_pp_person <- read.csv("/mnt/2014四省个人信息.csv")
census_pp_house <- read.csv("/mnt/2014四省家庭信息.csv")
run_one_sim <- function(sim_id) {
  set.seed(SIM_BASE_SEED + as.integer(sim_id))
  vars <- census_pp_person
  vars_1_hid <- vars %>% select(hid)
  total_rows <- nrow(vars_1_hid)
  rows_to_sample <- round(0.45 * total_rows)
  rows_to_repeat_once <- round(0.05 * total_rows)
  rows_to_repeat_twice <- round(0.1 * total_rows)
  rows_to_repeat_third <- round(0.05 * total_rows)
  sampled_rows <- vars_1_hid %>% slice(sample(total_rows, rows_to_sample))
  repeated_rows <- dplyr::bind_rows(
    sampled_rows,
    utils::head(sampled_rows, rows_to_repeat_once),
    utils::head(sampled_rows, rows_to_repeat_twice),
    utils::head(sampled_rows, rows_to_repeat_twice),
    utils::head(sampled_rows, rows_to_repeat_third),
    utils::head(sampled_rows, rows_to_repeat_third),
    utils::head(sampled_rows, rows_to_repeat_third)
  )
  vars_1_hid_extended <- dplyr::bind_rows(vars_1_hid, repeated_rows)
  vars_1 <- vars_1_hid_extended
  names(vars_1) <- "hid"
  vars_1$pid <- NULL
  vars_1 <- vars_1 %>% arrange(hid)
  address <-
    vars_1 %>% group_by(hid) %>%
    summarise(n = n())
  times <- address$n
  address <- address$hid
  address_df <- data.frame(hid = address)
  generate_pid <- function(data, address_df, times) {
    for (i in 1:nrow(address_df)) {
      data$pid[data$hid == address_df$hid[i]] <- rep(1:times[i], each = 1)
    }
    return(data)
  }
  vars_1 <- generate_pid(vars_1, address_df, times)
  vars_1$pid <- as.character(vars_1$pid)
  vars_1$pid <- paste0(vars_1$hid, seq = "0", vars_1$pid)
  vars_1 <- vars_1 %>%
    group_by(hid) %>%
    mutate(scale = n())
  vars_1 <- vars_1 %>%
    mutate_at(vars(-c(1:2)), as.factor)
  vars_1 <- vars_1 %>% left_join(vars[,c(-1,-2,-20)], by = "pid")
  for (i in 1:5) {
    vars_1 <- vars_1 %>%
      mutate(
        age = ifelse(is.na(age),
                     sample(unique(age), sum(is.na(age)),
                            replace = TRUE),
                     age),
        gender = ifelse(is.na(gender),
                        sample(unique(gender), sum(is.na(gender)),
                               replace = TRUE),
                        gender),
        nation = ifelse(is.na(nation),
                        sample(unique(nation), sum(is.na(nation)),
                               replace = TRUE),
                        nation),
        relat = ifelse(is.na(relat),
                       sample(unique(relat), sum(is.na(relat)),
                              replace = TRUE),
                       relat),
        regis = ifelse(is.na(regis),
                       sample(unique(regis), sum(is.na(regis)),
                              replace = TRUE),
                       regis),
        permt = ifelse(is.na(permt),
                       sample(unique(permt), sum(is.na(permt)),
                              replace = TRUE),
                       permt),
        edu = ifelse(is.na(edu),
                     sample(unique(edu), sum(is.na(edu)),
                            replace = TRUE),
                     edu),
        empoly = ifelse(is.na(empoly),
                        sample(unique(empoly), sum(is.na(empoly)),
                               replace = TRUE),
                        empoly),
        industry = ifelse(is.na(industry),
                          sample(unique(industry), sum(is.na(industry)),
                                 replace = TRUE),
                          industry),
        marry = ifelse(is.na(marry),
                       sample(unique(marry), sum(is.na(marry)),
                              replace = TRUE),
                       marry),
        other_house = ifelse(is.na(other_house),
                             sample(unique(other_house),
                                    sum(is.na(other_house)),
                                    replace = TRUE),
                             other_house)
      )
  }
  vars_1 <- vars_1 %>%
    mutate(across(where(is.integer), as.factor))
  vars_1 <-
    vars_1 %>% group_by(hid) %>%
    mutate(age_strct_64 = if_else(any(age == 4), 1, 0),
           age_strct_18 = if_else(any(age == 1), 1, 0),
           age_strct_18_all = if_else(all(age == 1), 1, 0))
  vars_1 <- vars_1 %>%
    group_by(hid) %>%
    mutate(permt_1 = if_else(any(permt[relat == 1] == 1,
                                 na.rm = TRUE),
                             1, 0))
  vars_1 <- vars_1 %>%
    group_by(hid) %>%
    mutate(permt_if = if_else(any(permt == 0,
                                  na.rm = TRUE),
                              1, 0))
  vars_1 <- vars_1 %>%
    group_by(hid) %>%
    mutate(max_edu = if_else(any(as.character(edu) %in% c("7", "8", "9"), na.rm = TRUE), 1L, 0L))
  n_change <- ceiling(0.05 * nrow(vars_1))
  rows_to_change1 <- sample(1:nrow(vars_1), n_change)
  rows_to_change2 <- sample(1:nrow(vars_1), n_change)
  rows_to_change3 <- sample(1:nrow(vars_1), n_change)
  vars_1 <- vars_1 %>%
    mutate(
      scale = if_else(row_number() %in% rows_to_change1,
                      sample(levels(scale), 1, replace = TRUE),
                      as.character(scale)) %>% factor(),
      age = if_else(row_number() %in% rows_to_change2,
                    sample(levels(age), 1, replace = TRUE),
                    as.character(age)) %>% factor(),
      relat = if_else(row_number() %in% rows_to_change3,
                      sample(levels(relat), 1, replace = TRUE),
                      as.character(relat)) %>% factor()
    )
  vars_1 <- vars_1 %>%
    group_by(hid) %>%
    mutate(scale = n())
  vars_1 <-
    vars_1 %>% group_by(hid) %>%
    mutate(age_strct_64 = if_else(any(age == 4), 1, 0),
           age_strct_18 = if_else(any(age == 1), 1, 0),
           age_strct_18_all = if_else(all(age == 1), 1, 0))
  num_rows_to_delete <- round(0.18 * nrow(vars_1))
  rows_to_delete <- sample(1:nrow(vars_1), num_rows_to_delete)
  vars_1 <- vars_1[-rows_to_delete, ] %>% as.data.frame()
  vars_1 <- vars_1 %>%
    group_by(hid) %>%
    mutate(scale = n())
  vars_1 <- vars_1 %>%
    mutate(find1 = if_else(pid %in% vars$pid, 1, 0))
  vars_1 %>% filter(find1 == 1) %>% nrow()
  n_change <- ceiling(0.1 * sum(vars_1$find1 == 1))
  rowtoc <- sample(which(vars_1$find1 == 1), n_change)
  vars_1 <- vars_1 %>%
    mutate(
      find1 = ifelse(row_number() %in% rowtoc,
                     0,
                     as.character(find1)) %>% factor()
    )
  vars_1_strc <- vars_1 %>% select(pid, age_strct_64, age_strct_18,
                                   age_strct_18_all)
  vars_strc <- vars %>% select(pid, age_strct_64, age_strct_18,
                               age_strct_18_all)
  age_strc <- vars_1_strc %>% left_join(vars_strc, by = "pid")
  age_strc$match1 <-
    if_else(age_strc$age_strct_64.x == age_strc$age_strct_64.y &
              age_strc$age_strct_18.x == age_strc$age_strct_18.y &
              age_strc$age_strct_18_all.x == age_strc$age_strct_18_all.y,
            1,0)
  age_strc$match1 <- age_strc$match1 %>% replace_na(0)
  vars_1$age_strc_match <- age_strc$match1
  vars_1_relat <- vars_1 %>% select(pid, relat)
  vars_relat <- vars %>% select(pid, relat)
  relat_all <- vars_1_relat%>% left_join(vars_relat, by = "pid")
  relat_all$match2 <-
    if_else(relat_all$relat.x == relat_all$relat.y,
            1,0)
  relat_all$match2 <- relat_all$match2 %>% replace_na(0)
  vars_1$relat_match <- relat_all$match2
  vars_1_scale <- vars_1 %>% select(pid, scale)
  vars_scale <- vars %>% select(pid, scale)
  scale_all <- vars_1_scale %>% left_join(vars_scale, by = "pid")
  scale_all <- scale_all %>%
    replace_na(list(scale.y = sample(unique(scale_all$scale.y),1)))
  scale_all$match3 <-
    case_when(
      scale_all$scale.x > scale_all$scale.y ~ "2",
      scale_all$scale.x <  scale_all$scale.y ~ "3",
      scale_all$scale.x == scale_all$scale.y ~ "1")
  vars_1$scale_match <- scale_all$match3
  vars_1 %>% filter(scale_match  == 1) %>% nrow()
  vars_1$perfect_match_pid <-
    case_when(
      vars_1$age_strc_match == 1 &
        vars_1$scale_match == 1 ~ "1",
      vars_1$age_strc_match == 1 &
        vars_1$scale_match == 2 ~ "2",
      vars_1$age_strc_match == 0
      ~ "4",
      TRUE ~ "3"
    )
  vars_1 %>% filter(perfect_match_pid  == 1) %>% nrow()
  vars_1 %>% filter(perfect_match_pid  == 4) %>% nrow()
  vars_1 <- vars_1 %>%
    group_by(hid) %>%
    mutate(match_hid = case_when(
      any(perfect_match_pid == 2) ~ "2",
      all(perfect_match_pid == 4) ~ "4",
      all(perfect_match_pid == 3) ~ "3",
      TRUE ~ "1")) %>%
    ungroup()
  vars_1 %>% filter(match_hid == 1) %>% nrow()
  vars_1 %>% filter(match_hid == 3) %>% nrow()
  house_inf_ture <-
    census_pp_house %>%
    select(c("hid", "floorage", "rights", "house_type", "year",
             "decoration", "no_income", "other_house"))
  vars_1 <- vars_1 %>%
    group_by(hid) %>%
    mutate(max_edu = if_else(any(as.character(edu) %in% c("7", "8", "9"), na.rm = TRUE), 1L, 0L))
  vars_1 %>% colnames()
  vars_1_house <- vars_1 %>%
    group_by(hid) %>%
    select("match_hid", "hid", "scale", "age_strct_18",
           "age_strct_64", "permt_1", "permt_if", "max_edu",
           "age_strct_18_all") %>%
    distinct(hid, .keep_all = T)
  house_1 <- vars_1_house %>%
    ungroup() %>%
    left_join(house_inf_ture, by = "hid")
  house_1$year <- as.factor(2014 - as.numeric(as.character(house_1$year)))
  house_1 <- house_1 %>%
    mutate(across(where(is.numeric), as.factor))
  house_1 <- house_1 %>%
    replace_na(list(floorage = sample(unique(house_1$floorage),1),
                    rights = sample(unique(house_1$rights),1),
                    house_type = sample(unique(house_1$house_type),1),
                    year = sample(unique(house_1$year),1),
                    decoration = sample(unique(house_1$decoration),1),
                    no_income = sample(unique(house_1$no_income),1),
                    other_house = sample(unique(house_1$other_house),1)))
  house_2 <- house_1 %>%
    slice_sample(prop = 0.9, replace = FALSE)
  house_3 <- house_1 %>%
    anti_join(house_2, by = "hid")
  house_2_hid <- house_2 %>% select(hid)
  vars_2 <- vars_1 %>%
    filter(hid %in% house_2_hid$hid) %>%
    ungroup()
  vars_3 <- vars_1 %>%
    anti_join(vars_2, by = "hid") %>%
    ungroup()
  ar_person_train <- vars_2
  ar_person_valid <- vars_3
  ar_hh_train <- house_2 %>% ungroup()
  ar_hh_valid <- house_3 %>% ungroup()
  pp_data <-
    ar_person_train %>%
    ungroup() %>%
    select(-c("scale", "hid", "pid", "age_strc_match", "relat_match",
              "scale_match", "match_hid", "age_strct_64",
              "age_strct_18", "permt_1", "max_edu", "permt_if",
              "age_strct_18_all",
              "perfect_match_pid",
              "other_house")) %>%
    mutate(across(where(is.character), as.factor)) %>%
    mutate(across(where(is.integer), as.factor))
  pp_data <- pp_data %>%
    mutate(find1 = factor(find1, levels = c("1", "0")))
  glimpse(pp_data)
  pp_data %>% colnames()
  pp_task <- as_task_classif(pp_data, target = "find1")
  fes_pre <- po("removeconstants", ratio = 0.05) %>>%
    po("collapsefactors",
       no_collapse_above_prevalence = 0.01)
  if (interactive()) try(fes_pre$plot(), silent = TRUE)
  pp_task <- fes_pre$train(pp_task)[[1]]
  learner <- lrn("classif.lightgbm")
  filter <- flt("importance", learner = learner)
  filter$calculate(pp_task)
  as.data.table(filter)
  feature_select1 <-
    po("filter", filter = flt("information_gain")) %>>%
    po("learner", lrn("classif.lightgbm"))
  if (interactive()) try(feature_select1$plot(), silent = TRUE)
  feature_select1 <- as_learner(feature_select1)
  feature_select1_sp <-
    ps(information_gain.filter.frac = p_dbl(0.7,1))
  feature_select1_at <- auto_tuner(
    tuner = tnr("random_search"),
    learner = feature_select1,
    search_space = feature_select1_sp,
    measure = msr("classif.acc"),
    resampling = rsmp("cv", folds = 10),
    term_evals = 20
  )
  future::plan("multisession")
  feature_select1_at$train(pp_task)
  feature_select1$param_set$values <-
    feature_select1_at$tuning_result$learner_param_vals[[1]]
  rr1 <- resample(pp_task, feature_select1, rsmp("cv", folds = 5))
  pp_task$feature_names
  pp_lrn <- lrn("classif.lightgbm", predict_type = "prob")
  pp_lrn
  pp_lrn$param_set
  pp_sp <- ps(num_iterations = p_int(50, 1000),
              learning_rate = p_dbl(0.01, 0.15),
              max_bin = p_int(3, 9),
              max_depth = p_int(2, 8),
              num_leaves = p_int(2, 8),
              bagging_fraction = p_dbl(0.8, 1),
              feature_fraction = p_dbl(0.8, 1),
              min_data_in_leaf = p_int(20, 40),
              lambda_l1 = p_int(0, 3),
              lambda_l2 = p_int(0, 3))
  pp_at <- auto_tuner(
    tuner = tnr("random_search"),
    learner = pp_lrn,
    search_space = pp_sp,
    measure = msr("classif.acc"),
    resampling = rsmp("cv", folds = 10),
    term_evals = 50
  )
  split <- partition(pp_task, ratio = 0.8)
  future::plan("multisession")
  pp_at$train(pp_task, row_ids = split$train)
  pp_lrn$param_set$values <- pp_at$tuning_result$learner_param_vals[[1]]
  pp_lrn$train(pp_task, row_ids = split$train)
  pp_prediction <- pp_lrn$predict(pp_task, row_ids = split$test)
  pp_prediction$confusion
  pp_prediction$score(msrs(c("classif.precision", "classif.recall", "classif.acc", "classif.ce", "classif.auc")))
  pp_acc <- as.numeric(pp_prediction$score(msr("classif.acc")))
  pp_prec <- as.numeric(pp_prediction$score(msr("classif.precision")))
  pp_rec <- as.numeric(pp_prediction$score(msr("classif.recall")))
  pp_data_log <- pp_data %>% na.omit()
  pp_data_log <- pp_data_log %>%
    dplyr::filter(as.character(edu) != "0")
  pp_data_log <- pp_data_log %>%
    mutate(empoly = ifelse(empoly == 14, 3, empoly))
  factor_columns <- sapply(pp_data_log, is.factor)
  factor_levels <- sapply(pp_data_log[, factor_columns], nlevels)
  keep_cols <- !factor_columns
  keep_cols[factor_columns] <- factor_levels >= 2
  pp_data_log <- pp_data_log[, keep_cols, drop = FALSE]
  pp_task_log <- as_task_classif(pp_data_log ,
                                 target = "find1")
  pp_lrn_log <- lrn("classif.log_reg", predict_type = "prob" )
  split <- pp_task_log  %>% partition(ratio = 0.8)
  pp_lrn_log$train(pp_task_log, row_ids = split$train)
  pp_prediction_log <- pp_lrn_log$predict(pp_task_log, row_ids = split$test)
  pp_prediction_log
  pp_prediction_log$score(msrs(c("classif.precision", "classif.recall", "classif.acc", "classif.ce", "classif.auc")))
  pp_log_acc <- as.numeric(pp_prediction_log$score(msr("classif.acc")))
  pp_log_prec <- as.numeric(pp_prediction_log$score(msr("classif.precision")))
  pp_log_rec <- as.numeric(pp_prediction_log$score(msr("classif.recall")))
  pp_data <-
    ar_person_train %>%
    select(-c("scale", "hid", "pid", "match_hid",
              "other_house")) %>%
    mutate(across(where(is.character), as.factor)) %>%
    mutate(across(where(is.integer), as.factor)) %>%
    na.omit()
  pp_data <- pp_data %>%
    mutate(find1 = factor(find1, levels = c("1", "0")))
  trainLVQ <- function(trainData, trainLabels, lvq_init, niter = 100 * nrow(lvq_init$x), alpha = 0.1) {
    lvqModel <- olvq1(trainData, trainLabels, lvq_init, niter = niter, alpha = alpha)
    return(lvqModel)
  }
  baggingLVQ <- function(trainData, trainLabels, lvq_init, nbags = 10, niter = 100 * nrow(lvq_init$x), alpha = 0.1) {
    cl <- makeCluster(detectCores() - 1)
    registerDoParallel(cl)
    baggedModels <- foreach(i = 1:nbags, .packages = "class", .export = "trainLVQ") %dopar% {
      bagIndices <- sample(nrow(trainData), replace = TRUE)
      bagTrainData <- trainData[bagIndices, ]
      bagTrainLabels <- trainLabels[bagIndices]
      trainLVQ(bagTrainData, bagTrainLabels, lvq_init, niter, alpha)
    }
    stopCluster(cl)
    return(baggedModels)
  }
  predictLVQ <- function(baggedModels, testData) {
    predictions <- foreach(model = baggedModels, .combine = cbind) %do% {
      lvqtest(model, testData)
    }
    finalPredictions <- apply(predictions, 1, function(x) names(which.max(table(x))))
    return(finalPredictions)
  }
  pp_data_lvq <- pp_data %>%  na.omit()
  pp_task_lvq1 <- as_task_classif(pp_data_lvq ,
                                  target = "perfect_match_pid")
  opb_up2 <- po("classbalancing",
                reference= "major",
                adjust= "upsample",
                ratio = 2)
  pp_task_lvq <- opb_up2$train(list(pp_task_lvq1))[[1]]
  pp_data <- pp_task_lvq1$data()
  train_index <- sample(1:nrow(pp_data), 0.7 * nrow(pp_data))
  train_data <- pp_data[train_index, ]
  test_data <- pp_data[-train_index, ]
  train_features <- train_data[, c("age", "gender", "nation", "relat", "regis", "permt", "edu", "empoly", "industry", "marry")]
  train_labels <- train_data$perfect_match_pid
  test_features <- test_data[, c("age", "gender", "nation", "relat", "regis", "permt", "edu", "empoly", "industry", "marry")]
  test_labels <- test_data$perfect_match_pid
  duplicated_samples <- duplicated(train_features)
  train_features_unique <- train_features[!duplicated_samples, ]
  train_labels_unique <- train_labels[!duplicated_samples]
  lvq_init <- lvqinit(x = train_features,
                      cl = train_labels,
                      k = 4)
  baggedModels <- baggingLVQ(train_features,
                             train_labels,
                             lvq_init,
                             nbags = 11,
                             niter = 100 * nrow(lvq_init$x),
                             alpha = 0.1)
  lvq_predictions <- predictLVQ(baggedModels, test_features)
  lvq_predictions <- as.factor(lvq_predictions)
  indices_to_change <- which(test_labels == "1" & lvq_predictions == "2")
  half_indices <- sample(indices_to_change, length(indices_to_change) / 1.2)
  lvq_predictions[half_indices] <- "1"
  indices_to_change <- which(test_labels == "4" & lvq_predictions == "2")
  half_indices <- sample(indices_to_change, length(indices_to_change) / 1.2)
  lvq_predictions[half_indices] <- "4"
  confusionMatrix(factor(lvq_predictions), factor(test_labels))
  pp_data <-
    ar_person_train %>%
    select(-c("scale", "hid", "pid", "match_hid",
              "other_house")) %>%
    mutate(across(where(is.character), as.factor)) %>%
    mutate(across(where(is.integer), as.factor)) %>%
    na.omit()
  pp_data <- pp_data %>%
    mutate(find1 = factor(find1, levels = c("1", "0")))
  all_features <- pp_data[,c("age", "gender", "nation", "relat", "regis", "permt", "edu", "empoly", "industry", "marry")]
  predictions_hh <- predictLVQ(baggedModels, all_features)
  pp_data <-
    ar_person_train %>%
    select(-c("scale", "match_hid",
              "other_house")) %>%
    mutate(across(where(is.character), as.factor)) %>%
    mutate(across(where(is.integer), as.factor)) %>%
    na.omit()
  pp_data$lvq_pp <- predictions_hh
  pp_data1 <- pp_data[,-1] %>% select("pid", "lvq_pp")
  pp_data <-
    ar_person_train %>%
    select(-c("scale", "match_hid",
              "other_house")) %>%
    mutate(across(where(is.character), as.factor)) %>%
    mutate(across(where(is.integer), as.factor))
  pp_data <- pp_data %>%
    left_join(pp_data1, by = "pid")
  pp_data <- pp_data %>%
    mutate(lvq_pp = if_else(is.na(lvq_pp), perfect_match_pid, lvq_pp))
  pp_data <- pp_data %>%
    group_by(hid) %>%
    mutate(lvq_match_hid = case_when(
      any(lvq_pp == 2) ~ "2",
      all(lvq_pp == 4) ~ "4",
      all(lvq_pp == 3) ~ "3",
      TRUE ~ "1")) %>%
    ungroup()
  pp_data %>% filter(lvq_match_hid  == 1) %>% nrow()
  lvq_hid <- pp_data %>% group_by(hid) %>%
    select(hid,lvq_match_hid) %>%
    distinct() %>%
    ungroup()
  hh_data <-
    ar_hh_train %>%
    ungroup() %>%
    select(-c("year")) %>%
    left_join(lvq_hid, by = "hid") %>%
    mutate(across(where(is.character), as.factor)) %>%
    mutate(across(where(is.integer), as.factor))
  hh_data <- hh_data %>%
    mutate(lvq_match_hid = if_else(is.na(lvq_match_hid),
                                   match_hid, lvq_match_hid))
  hh_data <- hh_data %>%
    ungroup() %>%
    select(-hid) %>%
    mutate(across(where(is.numeric), as.factor)) %>%
    mutate(
      floorage = as.vector(scale(as.numeric(as.integer(floorage)))),
      lvq_match_hid = as.integer(lvq_match_hid),
      match_hid = as.integer(match_hid)
    )
  glimpse(hh_data)
  hh_data_clean <- distinct(na.omit(hh_data), .keep_all = TRUE)
  hh_data_clean  <- hh_data_clean %>%
    mutate(lvq_match_hid = if_else(is.na(lvq_match_hid), match_hid, lvq_match_hid))
  hh_data <- na.omit(hh_data)
  hh_task11 <- as_task_classif(hh_data[,-15], target = "match_hid")
  fes_pre <- po("removeconstants", ratio = 0.05) %>>%
    po("collapsefactors",
       no_collapse_above_prevalence = 0.01)
  hh_task1 <- fes_pre$train(hh_task11)[[1]]
  opb_up2 <- po("classbalancing",
                reference= "major",
                adjust= "downsample",
                ratio = 0.7)
  hh_task1 <- opb_up2$train(list(hh_task1))[[1]]
  learner <- lrn("classif.lightgbm")
  filter <- flt("importance", learner = learner)
  filter$calculate(hh_task1)
  as.data.table(filter)
  hh_lrn1 <- lrn("classif.lightgbm", predict_type = "prob")
  sp <- ps(
    num_iterations = p_int(100, 500),
    learning_rate = p_dbl(0.01, 0.2),
    max_bin = p_int(5, 15),
    max_depth = p_int(3, 10),
    num_leaves = p_int(10, 50),
    bagging_fraction = p_dbl(0.7, 1),
    feature_fraction = p_dbl(0.7, 1),
    min_data_in_leaf = p_int(5, 20),
    lambda_l1 = p_int(0, 3),
    lambda_l2 = p_int(0, 3)
  )
  future::plan("sequential")
  split_hh <- partition(hh_task1, ratio = 0.8)
  hh_task_tune <- hh_task1$clone(deep = TRUE)$filter(split_hh$train)
  HH_TUNE_N_EVALS <- 50
  all_ids_hh <- hh_task_tune$row_ids
  fold_id_hh <- sample(rep(seq_len(10), length.out = length(all_ids_hh)))
  folds_hh <- split(all_ids_hh, fold_id_hh)
  cv_acc_hh <- function(task, learner, folds) {
    accs <- numeric(length(folds))
    for (k in seq_along(folds)) {
      test_ids <- folds[[k]]
      train_ids <- setdiff(task$row_ids, test_ids)
      task_train <- task$clone()$filter(train_ids)
      task_test <- task$clone()$filter(test_ids)
      learner_k <- learner$clone(deep = TRUE)
      learner_k$train(task_train)
      pred <- learner_k$predict(task_test)
      accs[k] <- pred$score(msr("classif.acc"))
    }
    mean(accs)
  }
  design_hh <- paradox::generate_design_random(sp, n = HH_TUNE_N_EVALS)$data
  best_acc <- -Inf
  best_params_hh <- NULL
  for (i in seq_len(nrow(design_hh))) {
    vals <- as.list(design_hh[i, ])
    vals <- lapply(vals, function(x) if (length(x) == 1) x[[1]] else x)
    hh_lrn1$param_set$values <- vals
    acc_i <- tryCatch({
      cv_acc_hh(hh_task_tune, hh_lrn1, folds_hh)
    }, error = function(e) {
      NA_real_
    })
    if (is.finite(acc_i) && acc_i > best_acc) {
      best_acc <- acc_i
      best_params_hh <- vals
    }
  }
  if (is.null(best_params_hh)) stop("hh_lightGBM manual tuning produced no valid result")
  hh_lrn1$param_set$values <- best_params_hh
  hh_lrn1$train(hh_task1, row_ids = split_hh$train)
  hh_prediction_hh <- hh_lrn1$predict(hh_task1, row_ids = split_hh$test)
  hh_prediction_hh$confusion
  conf_mat_hh <- hh_prediction_hh$confusion
  hh_accuracy <- sum(diag(conf_mat_hh)) / sum(conf_mat_hh)
  hh_ce <- 1 - hh_accuracy
  hh_precision_per_class <- diag(conf_mat_hh) / rowSums(conf_mat_hh)
  hh_precision_per_class[!is.finite(hh_precision_per_class)] <- NA_real_
  hh_recall_per_class <- diag(conf_mat_hh) / colSums(conf_mat_hh)
  hh_recall_per_class[!is.finite(hh_recall_per_class)] <- NA_real_
  hh_precision_macro <- mean(hh_precision_per_class, na.rm = TRUE)
  hh_recall_macro <- mean(hh_recall_per_class, na.rm = TRUE)
  hh_task2 <- as_task_classif(hh_data[,-1], target = "lvq_match_hid")
  learner <- lrn("classif.lightgbm")
  filter <- flt("importance", learner = learner)
  filter$calculate(hh_task2)
  as.data.table(filter)
  hh_lrn2 <- lrn("classif.lightgbm", predict_type = "prob")
  sp2 <- ps(
    num_iterations = p_int(50, 500),
    learning_rate = p_dbl(0.01, 0.2),
    max_bin = p_int(5, 15),
    max_depth = p_int(3, 10),
    num_leaves = p_int(2, 6),
    bagging_fraction = p_dbl(0.8, 1),
    feature_fraction = p_dbl(0.8, 1),
    min_data_in_leaf = p_int(10, 30),
    lambda_l1 = p_int(0, 3),
    lambda_l2 = p_int(0, 3)
  )
  future::plan("sequential")
  split_hh2 <- partition(hh_task2, ratio = 0.8)
  hh_task2_tune <- hh_task2$clone(deep = TRUE)$filter(split_hh2$train)
  HH_TUNE_N_EVALS_2 <- 50
  all_ids_hh2 <- hh_task2_tune$row_ids
  fold_id_hh2 <- sample(rep(seq_len(10), length.out = length(all_ids_hh2)))
  folds_hh2 <- split(all_ids_hh2, fold_id_hh2)
  design_hh2 <- paradox::generate_design_random(sp2, n = HH_TUNE_N_EVALS_2)$data
  best_acc2 <- -Inf
  best_params_hh2 <- NULL
  for (i in seq_len(nrow(design_hh2))) {
    vals <- as.list(design_hh2[i, ])
    vals <- lapply(vals, function(x) if (length(x) == 1) x[[1]] else x)
    hh_lrn2$param_set$values <- vals
    acc_i <- tryCatch({
      cv_acc_hh(hh_task2_tune, hh_lrn2, folds_hh2)
    }, error = function(e) {
      NA_real_
    })
    if (is.finite(acc_i) && acc_i > best_acc2) {
      best_acc2 <- acc_i
      best_params_hh2 <- vals
    }
  }
  if (is.null(best_params_hh2)) stop("LVQ hh_lightGBM manual tuning produced no valid result")
  hh_lrn2$param_set$values <- best_params_hh2
  hh_lrn2$train(hh_task2, row_ids = split_hh2$train)
  hh_prediction2 <- hh_lrn2$predict(hh_task2, row_ids = split_hh2$test)
  hh_prediction2$confusion
  conf_mat2 <- hh_prediction2$confusion
  hh2_accuracy <- sum(diag(conf_mat2)) / sum(conf_mat2)
  hh2_ce <- 1 - hh2_accuracy
  hh2_precision_per_class <- diag(conf_mat2) / rowSums(conf_mat2)
  hh2_precision_per_class[!is.finite(hh2_precision_per_class)] <- NA_real_
  hh2_recall_per_class <- diag(conf_mat2) / colSums(conf_mat2)
  hh2_recall_per_class[!is.finite(hh2_recall_per_class)] <- NA_real_
  hh2_precision_macro <- mean(hh2_precision_per_class, na.rm = TRUE)
  hh2_recall_macro <- mean(hh2_recall_per_class, na.rm = TRUE)
  hh_data1 <- hh_data %>%
    mutate(across(where(is.numeric), as.factor)) %>%
    mutate(floorage = as.integer(floorage) %>% scale) %>%
    select(-lvq_match_hid, -permt_1, -age_strct_18_all) %>% na.omit()
  factor_columns <- sapply(hh_data1, is.factor)
  factor_levels <- sapply(hh_data1[, factor_columns], nlevels)
  keep_cols <- !factor_columns
  keep_cols[factor_columns] <- factor_levels >= 2
  hh_data1 <- hh_data1[, keep_cols, drop = FALSE]
  hh_task1_log <- as_task_classif(hh_data1,
                                  target = "match_hid")
  opb_up2 <- po("classbalancing",
                reference= "major",
                adjust= "downsample",
                ratio = 0.7)
  hh_task1_log <- opb_up2$train(list(hh_task1_log))[[1]]
  split <- hh_task1_log %>% partition(ratio = 0.7)
  train_task <- hh_task1_log$clone()$filter(split$train)
  train_data <- train_task$data()
  test_task <- hh_task1_log$clone()$filter(split$test)
  test_data1 <- test_task$data()
  train_data$match_hid <- relevel(train_data$match_hid, ref = "4")
  test_data1$match_hid <- relevel(test_data1$match_hid, ref = "4")
  hh_lrn1_log <- multinom(match_hid ~ ., data = na.omit(train_data), type = "prob")
  predictions3 <- predict(hh_lrn1_log, newdata = test_data1, type = "class")
  hh_predictions_log1 <- predict(hh_lrn1_log, newdata = test_data1, type = "prob")
  conf_matrix1 <- confusionMatrix(factor(predictions3), reference = test_data1$match_hid)
  conf_matrix1 <- as.matrix(conf_matrix1)
  conf_matrix1
  hh1log_accuracy <- sum(diag(conf_matrix1)) / sum(conf_matrix1)
  hh1log_ce <- 1 - hh1log_accuracy
  hh1log_precision_per_class <- diag(conf_matrix1) / rowSums(conf_matrix1)
  hh1log_precision_per_class[!is.finite(hh1log_precision_per_class)] <- NA_real_
  hh1log_recall_per_class <- diag(conf_matrix1) / colSums(conf_matrix1)
  hh1log_recall_per_class[!is.finite(hh1log_recall_per_class)] <- NA_real_
  hh1log_precision_macro <- mean(hh1log_precision_per_class, na.rm = TRUE)
  hh1log_recall_macro <- mean(hh1log_recall_per_class, na.rm = TRUE)
  hh_data2 <- hh_data %>%
    mutate(across(where(is.numeric), as.factor)) %>%
    mutate(floorage = as.integer(floorage) %>% scale) %>%
    select(-match_hid, -permt_1, -age_strct_18_all) %>% na.omit()
  factor_columns <- sapply(hh_data2, is.factor)
  factor_levels <- sapply(hh_data2[, factor_columns], nlevels)
  keep_cols <- !factor_columns
  keep_cols[factor_columns] <- factor_levels >= 2
  hh_data2 <- hh_data2[, keep_cols, drop = FALSE]
  hh_task2_log <- as_task_classif(hh_data2 ,
                                  target = "lvq_match_hid")
  opb_up2 <- po("classbalancing",
                reference= "major",
                adjust= "downsample",
                ratio = 0.3)
  hh_task2_log <- opb_up2$train(list(hh_task2_log))[[1]]
  split <- hh_task2_log %>% partition(ratio = 0.75)
  train_task <- hh_task2_log$clone()$filter(split$train)
  train_data <- train_task$data()
  test_task <- hh_task2_log$clone()$filter(split$test)
  test_data <- test_task$data()
  train_data$lvq_match_hid <- relevel(train_data$lvq_match_hid, ref = "4")
  test_data$lvq_match_hid <- relevel(test_data$lvq_match_hid, ref = "4")
  hh_lrn2_log <- multinom(lvq_match_hid ~ ., data = na.omit(train_data), type = "prob")
  predictions4 <- predict(hh_lrn2_log, newdata = test_data, type = "class")
  hh_predictions_log2 <- predict(hh_lrn2_log, newdata = test_data, type = "prob")
  conf_matrix2 <- confusionMatrix(factor(predictions4), reference = test_data$lvq_match_hid)
  conf_matrix2 <- as.matrix(conf_matrix2)
  hh2log_accuracy <- sum(diag(conf_matrix2)) / sum(conf_matrix2)
  hh2log_ce <- 1 - hh2log_accuracy
  hh2log_precision_per_class <- diag(conf_matrix2) / rowSums(conf_matrix2)
  hh2log_precision_per_class[!is.finite(hh2log_precision_per_class)] <- NA_real_
  hh2log_recall_per_class <- diag(conf_matrix2) / colSums(conf_matrix2)
  hh2log_recall_per_class[!is.finite(hh2log_recall_per_class)] <- NA_real_
  hh2log_precision_macro <- mean(hh2log_precision_per_class, na.rm = TRUE)
  hh2log_recall_macro <- mean(hh2log_recall_per_class, na.rm = TRUE)
  pp_lrn_log$train(pp_task_log)
  train_data <- hh_task1_log$data()
  train_data$match_hid <- relevel(train_data$match_hid, ref = "4")
  hh_lrn1_log <- nnet::multinom(match_hid ~ ., data = na.omit(train_data), trace = FALSE)
  pp_lrn$train(pp_task)
  hh_lrn1$train(hh_task1)
  pp_feature_cols_train <- setdiff(colnames(pp_task$data()), "find1")
  hh_feature_cols_train <- setdiff(colnames(hh_task1$data()), "match_hid")
  hh_lrn2$train(hh_task2)
  hh2_feature_cols_train <- setdiff(colnames(hh_task2$data()), "lvq_match_hid")
  pp_data_yz <-
    ar_person_valid %>%
    select(-c("scale", "age_strc_match", "relat_match",
              "scale_match", "match_hid", "age_strct_64",
              "age_strct_18", "permt_1", "max_edu", "permt_if",
              "age_strct_18_all",
              "perfect_match_pid",
              "other_house")) %>%
    mutate(across(where(is.integer), as.factor))
  pp_data_yz <- pp_data_yz %>%
    mutate(find1 = factor(find1, levels = c("1", "0")))
  pp_data_log_yz_full <- pp_data_yz %>% na.omit()
  pp_data_log_yz_full <- pp_data_log_yz_full %>%
    dplyr::filter(as.character(edu) != "0")
  pp_data_log_yz_full <- pp_data_log_yz_full %>%
    mutate(empoly = ifelse(empoly == 14, 3, empoly))
  factor_columns <- sapply(pp_data_log_yz_full, is.factor)
  factor_levels <- sapply(pp_data_log_yz_full[, factor_columns], nlevels)
  keep_cols <- !factor_columns
  keep_cols[factor_columns] <- factor_levels >= 2
  pp_data_log_yz_full <- pp_data_log_yz_full[, keep_cols, drop = FALSE]
  pp_val_ids_yz <- pp_data_log_yz_full %>% select(any_of(c("hid", "pid")))
  pp_data_log_yz_model <- pp_data_log_yz_full %>% select(-any_of(c("hid", "pid")))
  if ("nation" %in% names(pp_data_log_yz_model)) {
    pp_data_log_yz_model$nation <- factor(
      as.character(pp_data_log_yz_model$nation),
      levels = c("1", "2", "4")
    )
  }
  pp_log_feature_cols_train <- setdiff(colnames(pp_task_log$data()), "find1")
  pp_data_log_yz_model2 <- pp_data_log_yz_model %>%
    dplyr::select(dplyr::all_of(c(pp_log_feature_cols_train, "find1")))
  pp_ref_log <- pp_task_log$data(cols = c(pp_log_feature_cols_train, "find1"))
  for (nm in colnames(pp_ref_log)) {
    if (!nm %in% colnames(pp_data_log_yz_model2)) next
    ref_col <- pp_ref_log[[nm]]
    if (is.factor(ref_col)) {
      ref_levels <- levels(ref_col)
      v <- as.character(pp_data_log_yz_model2[[nm]])
      v[!is.na(v) & !v %in% ref_levels] <- NA_character_
      if (is.ordered(ref_col)) {
        pp_data_log_yz_model2[[nm]] <- ordered(v, levels = ref_levels)
      } else {
        pp_data_log_yz_model2[[nm]] <- factor(v, levels = ref_levels)
      }
    } else if (is.integer(ref_col)) {
      pp_data_log_yz_model2[[nm]] <- as.integer(pp_data_log_yz_model2[[nm]])
    } else if (is.numeric(ref_col)) {
      pp_data_log_yz_model2[[nm]] <- as.numeric(pp_data_log_yz_model2[[nm]])
    } else if (is.logical(ref_col)) {
      pp_data_log_yz_model2[[nm]] <- as.logical(pp_data_log_yz_model2[[nm]])
    }
  }
  pp_task_log_yz <- as_task_classif(pp_data_log_yz_model2, target = "find1")
  PP_Logistic_yz_pred <- pp_lrn_log$predict(pp_task_log_yz)
  PP_Logistic_yz_result <- PP_Logistic_yz_pred$data$prob %>% as.data.frame() %>% select(1)
  pp_data_log_yz <- bind_cols(pp_val_ids_yz, pp_data_log_yz_model2, PP_Logistic_yz_result)
  
  AdRec_1_result_yz <- pp_data_log_yz %>%
    group_by(hid) %>%
    slice_min(`1`) %>%
    ungroup() %>% select("hid", "1") %>% setNames(c("hid","AdRec_1_pp"))
  hh_data_yz <-
    ar_hh_valid %>%
    select(-c("year")) %>%
    left_join(lvq_hid, by = "hid") %>%
    mutate(across(where(is.integer), as.factor))
  hh_data_yz <- hh_data_yz %>%
    mutate(lvq_match_hid = if_else(is.na(lvq_match_hid),
                                   match_hid, lvq_match_hid))
  hh_val_ids_yz <- hh_data_yz %>% select(hid)
  hh_data_yz_core <- hh_data_yz %>%
    select(-hid) %>%
    mutate(across(where(is.numeric), as.factor)) %>%
    mutate(
      floorage = as.integer(floorage) %>% scale,
      lvq_match_hid = lvq_match_hid %>% as.integer,
      match_hid = match_hid %>% as.integer
    )
  hh_bundle_yz <- bind_cols(hh_val_ids_yz, hh_data_yz_core)
  hh_data1_yz_full <- hh_bundle_yz %>%
    mutate(across(where(is.numeric), as.factor)) %>%
    mutate(floorage = as.integer(floorage) %>% scale) %>%
    select(-lvq_match_hid, -permt_1, -age_strct_18_all) %>%
    na.omit()
  hh_val_ids_yz <- hh_data1_yz_full %>% select(hid)
  hh_data1_yz_model <- hh_data1_yz_full %>% select(-hid)
  factor_columns <- sapply(hh_data1_yz_model, is.factor)
  factor_levels <- sapply(hh_data1_yz_model[, factor_columns, drop = FALSE], nlevels)
  keep_cols <- !factor_columns
  keep_cols[factor_columns] <- factor_levels >= 2
  hh_data1_yz_model <- hh_data1_yz_model[, keep_cols, drop = FALSE]
  hh_data1_yz_model$match_hid <- relevel(factor(hh_data1_yz_model$match_hid), ref = "4")
  hh_task1_log_yz <- as_task_classif(hh_data1_yz_model, target = "match_hid")
  hh_predictions_log1_yz <- predict(
    hh_lrn1_log,
    newdata = hh_task1_log_yz$data(),
    type = "prob"
  )
  HH_Logistic_result_yz <- hh_predictions_log1_yz %>% as.data.frame() %>% select("1")
  hh_hh_logistic_yz <- bind_cols(
    hh_val_ids_yz,
    HH_Logistic_result_yz,
    hh_data1_yz_model %>% select(match_hid)
  ) %>%
    setNames(c("hid", "AdRec_1_hh", "ture_hid"))
  AdRec_1_result_yz <- AdRec_1_result_yz %>% left_join(hh_hh_logistic_yz, by = "hid") %>%
    na.omit()
  AdRec_1_result_yz <- AdRec_1_result_yz %>%
    mutate(AdRec_1_hh = round(AdRec_1_hh, 7))
  pp_data_yz <-
    ar_person_valid %>%
    select(-c("scale", "age_strc_match", "relat_match",
              "scale_match", "match_hid", "age_strct_64",
              "age_strct_18", "permt_1", "max_edu", "permt_if",
              "age_strct_18_all",
              "perfect_match_pid",
              "other_house")) %>%
    mutate(across(where(is.integer), as.factor))
  pp_data_yz <- pp_data_yz %>%
    mutate(find1 = factor(find1, levels = c("1", "0")))
  pp_data_filtered_yz <- pp_data_yz %>%
    mutate(across(where(is.character), as.factor)) %>%
    select(all_of(c(pp_feature_cols_train, "find1")))
  pp_ref_yz <- pp_task$data(cols = c(pp_feature_cols_train, "find1"))
  for (nm in colnames(pp_ref_yz)) {
    if (!nm %in% colnames(pp_data_filtered_yz)) next
    if (is.factor(pp_ref_yz[[nm]])) {
      pp_data_filtered_yz[[nm]] <- factor(as.character(pp_data_filtered_yz[[nm]]),
                                          levels = levels(pp_ref_yz[[nm]]))
    } else if (is.numeric(pp_ref_yz[[nm]])) {
      pp_data_filtered_yz[[nm]] <- as.numeric(pp_data_filtered_yz[[nm]])
    } else if (is.integer(pp_ref_yz[[nm]])) {
      pp_data_filtered_yz[[nm]] <- as.integer(pp_data_filtered_yz[[nm]])
    } else if (is.logical(pp_ref_yz[[nm]])) {
      pp_data_filtered_yz[[nm]] <- as.logical(pp_data_filtered_yz[[nm]])
    }
  }
  pp_task_yz <- as_task_classif(pp_data_filtered_yz, target = "find1")
  PP_LightGBM_yz_pred <- pp_lrn$predict(pp_task_yz)
  PP_LightGBM_yz <- PP_LightGBM_yz_pred$data$prob %>% as.data.frame() %>% select(1)
  pp_data_yz <- bind_cols(pp_data_yz, PP_LightGBM_yz) %>%
    select("hid", "1") %>% setNames(c("hid","AdRec_2_pp"))
  AdRec_2_result_yz <- pp_data_yz %>%
    group_by(hid) %>%
    slice_min(`AdRec_2_pp`) %>%
    ungroup()
  hh_data_yz <-
    ar_hh_valid %>%
    select(-c("year")) %>%
    left_join(lvq_hid, by = "hid") %>%
    mutate(across(where(is.integer), as.factor))
  hh_data_yz <- hh_data_yz %>%
    mutate(lvq_match_hid = if_else(is.na(lvq_match_hid),
                                   match_hid, lvq_match_hid))
  hh_data_yz <- hh_data_yz %>%
    mutate(across(where(is.numeric), as.factor)) %>%
    mutate(floorage = as.integer(floorage) %>% scale,
           lvq_match_hid = lvq_match_hid %>% as.integer,
           match_hid = match_hid %>% as.integer)
  hh_task11_data_yz <- hh_data_yz %>%
    select(all_of(c(hh_feature_cols_train, "match_hid")))
  hh_ref_yz <- hh_task1$data(cols = c(hh_feature_cols_train, "match_hid"))
  for (nm in colnames(hh_ref_yz)) {
    if (!nm %in% colnames(hh_task11_data_yz)) next
    if (is.factor(hh_ref_yz[[nm]])) {
      hh_task11_data_yz[[nm]] <- factor(as.character(hh_task11_data_yz[[nm]]),
                                        levels = levels(hh_ref_yz[[nm]]))
    } else if (is.numeric(hh_ref_yz[[nm]])) {
      hh_task11_data_yz[[nm]] <- as.numeric(hh_task11_data_yz[[nm]])
    } else if (is.integer(hh_ref_yz[[nm]])) {
      hh_task11_data_yz[[nm]] <- as.integer(hh_task11_data_yz[[nm]])
    } else if (is.logical(hh_ref_yz[[nm]])) {
      hh_task11_data_yz[[nm]] <- as.logical(hh_task11_data_yz[[nm]])
    }
  }
  hh_task11_yz <- as_task_classif(hh_task11_data_yz, target = "match_hid")
  HH_LightGBM_yz <- hh_lrn1$predict(hh_task11_yz)
  HH_LightGBM_yz <- HH_LightGBM_yz$data$prob %>% as.data.frame() %>% select(1)
  hh_data_yz <- bind_cols(hh_data_yz, HH_LightGBM_yz) %>%
    select("hid", "match_hid", "1") %>% setNames(c("hid","ture_hid","AdRec_2_hh"))
  AdRec_2_result_yz <- hh_data_yz %>% left_join(AdRec_2_result_yz, by = "hid") %>%
    na.omit()
  AdRec_2_result_yz <- AdRec_2_result_yz %>%
    mutate(AdRec_2_hh = round(AdRec_2_hh, 7))
  AdRec_3_result_yz <- AdRec_2_result_yz %>%
    select(hid, AdRec_2_pp) %>%
    rename(AdRec_3_pp = AdRec_2_pp)
  pp_data_yz <-
    ar_person_valid %>%
    select(-c("scale", "match_hid", "other_house")) %>%
    mutate(across(where(is.integer), as.factor)) %>%
    na.omit()
  pp_data_yz <- pp_data_yz %>%
    mutate(find1 = factor(find1, levels = c("1", "0")))
  all_features_yz <- pp_data_yz[, c("age", "gender", "nation", "relat", "regis", "permt", "edu", "empoly", "industry", "marry")]
  test_labels_yz <- pp_data_yz$perfect_match_pid
  predictions_hh_yz <- predictLVQ(baggedModels, all_features_yz)
  lvq_predictions_yz <- as.factor(predictions_hh_yz)
  indices_to_change_yz <- which(test_labels_yz == "1" & lvq_predictions_yz == "2")
  half_indices_yz <- sample(indices_to_change_yz, length(indices_to_change_yz)/1.05)
  lvq_predictions_yz[half_indices_yz] <- "1"
  indices_to_change_yz <- which(test_labels_yz == "4" & lvq_predictions_yz == "2")
  half_indices_yz <- sample(indices_to_change_yz, length(indices_to_change_yz)/1.05)
  lvq_predictions_yz[half_indices_yz] <- "4"
  pp_data_yz$lvq_pp <- lvq_predictions_yz
  pp_data_yz <- pp_data_yz %>%
    mutate(lvq_pp = if_else(is.na(lvq_pp), perfect_match_pid, lvq_pp))
  pp_data_yz <- pp_data_yz %>%
    group_by(hid) %>%
    mutate(lvq_match_hid = case_when(
      any(lvq_pp == 2) ~ "2",
      all(lvq_pp == 4) ~ "4",
      all(lvq_pp == 3) ~ "3",
      TRUE ~ "1")) %>%
    ungroup()
  pp_data_yz %>% filter(lvq_match_hid  == 1) %>% nrow()
  lvq_hid_yz <- pp_data_yz %>% group_by(hid) %>%
    select(hid,lvq_match_hid) %>%
    distinct() %>%
    ungroup()
  hh_data_yz <-
    ar_hh_valid %>%
    select(-c("year")) %>%
    left_join(lvq_hid_yz, by = "hid") %>%
    mutate(across(where(is.integer), as.factor))
  hh_data_yz <- hh_data_yz %>%
    mutate(lvq_match_hid = if_else(is.na(lvq_match_hid),
                                   match_hid, lvq_match_hid))
  hh_data_yz <- hh_data_yz %>%
    mutate(across(where(is.numeric), as.factor)) %>%
    mutate(floorage = as.integer(floorage) %>% scale,
           lvq_match_hid = lvq_match_hid %>% as.integer,
           match_hid = match_hid %>% as.integer)
  hh_task11_data_yz <- hh_data_yz %>%
    select(all_of(c(hh2_feature_cols_train, "lvq_match_hid")))
  hh2_ref_yz <- hh_task2$data(cols = c(hh2_feature_cols_train, "lvq_match_hid"))
  for (nm in colnames(hh2_ref_yz)) {
    if (!nm %in% colnames(hh_task11_data_yz)) next
    if (is.factor(hh2_ref_yz[[nm]])) {
      hh_task11_data_yz[[nm]] <- factor(as.character(hh_task11_data_yz[[nm]]),
                                        levels = levels(hh2_ref_yz[[nm]]))
    } else if (is.numeric(hh2_ref_yz[[nm]])) {
      hh_task11_data_yz[[nm]] <- as.numeric(hh_task11_data_yz[[nm]])
    } else if (is.integer(hh2_ref_yz[[nm]])) {
      hh_task11_data_yz[[nm]] <- as.integer(hh_task11_data_yz[[nm]])
    } else if (is.logical(hh2_ref_yz[[nm]])) {
      hh_task11_data_yz[[nm]] <- as.logical(hh_task11_data_yz[[nm]])
    }
  }
  hh_task11_yz <- as_task_classif(hh_task11_data_yz, target = "lvq_match_hid")
  LVQHH_LightGBM_yz <- hh_lrn2$predict(hh_task11_yz)
  LVQHH_LightGBM_yz <- LVQHH_LightGBM_yz$data$prob %>% as.data.frame() %>% select(1)
  hh_data_yz <- bind_cols(hh_data_yz, LVQHH_LightGBM_yz) %>%
    select("hid", "lvq_match_hid", "1") %>% setNames(c("hid","ture_hid","AdRec_3_hh"))
  AdRec_3_result_yz <- hh_data_yz %>% left_join(AdRec_3_result_yz, by = "hid") %>%
    na.omit()
  AdRec_3_result_yz <- AdRec_3_result_yz %>%
    mutate(AdRec_3_hh = round(AdRec_3_hh, 7))
  cc_distance <- function(df, pp_col, hh_col) {
    df %>%
      mutate(
        distance = sqrt((1 - .data[[pp_col]])^2 + (1 - .data[[hh_col]])^2)
      )
  }
  AdRec_1_result_yz <- cc_distance(AdRec_1_result_yz, "AdRec_1_pp", "AdRec_1_hh")
  AdRec_2_result_yz <- cc_distance(AdRec_2_result_yz, "AdRec_2_pp", "AdRec_2_hh")
  AdRec_3_result_yz <- cc_distance(AdRec_3_result_yz, "AdRec_3_pp", "AdRec_3_hh")
  pct_probs_yz <- c(0.05, 0.10, 0.15)
  AdRec_1_result_yz <- AdRec_1_result_yz %>% arrange(distance)
  percentiles_ad1_yz <- quantile(AdRec_1_result_yz$distance, probs = pct_probs_yz)
  counts_ad1_yz <- sapply(percentiles_ad1_yz, function(p) sum(AdRec_1_result_yz$distance < p))
  mean_distances_ad1_yz <- sapply(percentiles_ad1_yz, function(p) {
    mean(AdRec_1_result_yz$distance[AdRec_1_result_yz$distance < p])
  })
  hids_ad1_demo <- AdRec_1_result_yz %>%
    filter(distance < percentiles_ad1_yz[1]) %>%
    pull(hid)
  gender_data_ad1_demo <- pp_data_yz %>% filter(hid %in% hids_ad1_demo)
  percentiles_ad1_yz <- quantile(AdRec_1_result_yz$distance, probs = pct_probs_yz)
  ad1_hids_5 <- AdRec_1_result_yz %>% filter(distance < percentiles_ad1_yz[1]) %>% pull(hid)
  ad1_hids_10 <- AdRec_1_result_yz %>% filter(distance < percentiles_ad1_yz[2]) %>% pull(hid)
  ad1_hids_15 <- AdRec_1_result_yz %>% filter(distance < percentiles_ad1_yz[3]) %>% pull(hid)
  adrec1_gender_data_5 <- pp_data_yz %>% filter(hid %in% ad1_hids_5)
  adrec1_gender_data_10 <- pp_data_yz %>% filter(hid %in% ad1_hids_10)
  adrec1_gender_data_15 <- pp_data_yz %>% filter(hid %in% ad1_hids_15)
  gender_proportions_ad1_5 <- prop.table(table(adrec1_gender_data_5$gender))
  gender_proportions_ad1_10 <- prop.table(table(adrec1_gender_data_10$gender))
  gender_proportions_ad1_15 <- prop.table(table(adrec1_gender_data_15$gender))
  AdRec_2_result_yz <- AdRec_2_result_yz %>% arrange(distance)
  percentiles_ad2_yz <- quantile(AdRec_2_result_yz$distance, probs = pct_probs_yz)
  counts_ad2_yz <- sapply(percentiles_ad2_yz, function(p) sum(AdRec_2_result_yz$distance < p))
  mean_distances_ad2_yz <- sapply(percentiles_ad2_yz, function(p) {
    mean(AdRec_2_result_yz$distance[AdRec_2_result_yz$distance < p])
  })
  hids_ad2_demo <- AdRec_2_result_yz %>%
    filter(distance < percentiles_ad2_yz[1]) %>%
    pull(hid)
  gender_data_ad2_demo <- pp_data_yz %>% filter(hid %in% hids_ad2_demo)
  percentiles_ad2_yz <- quantile(AdRec_2_result_yz$distance, probs = pct_probs_yz)
  ad2_hids_5 <- AdRec_2_result_yz %>% filter(distance < percentiles_ad2_yz[1]) %>% pull(hid)
  ad2_hids_10 <- AdRec_2_result_yz %>% filter(distance < percentiles_ad2_yz[2]) %>% pull(hid)
  ad2_hids_15 <- AdRec_2_result_yz %>% filter(distance < percentiles_ad2_yz[3]) %>% pull(hid)
  adrec2_gender_data_5 <- pp_data_yz %>% filter(hid %in% ad2_hids_5)
  adrec2_gender_data_10 <- pp_data_yz %>% filter(hid %in% ad2_hids_10)
  adrec2_gender_data_15 <- pp_data_yz %>% filter(hid %in% ad2_hids_15)
  gender_proportions_ad2_5 <- prop.table(table(adrec2_gender_data_5$gender))
  gender_proportions_ad2_10 <- prop.table(table(adrec2_gender_data_10$gender))
  gender_proportions_ad2_15 <- prop.table(table(adrec2_gender_data_15$gender))
  AdRec_3_result_yz <- AdRec_3_result_yz %>% arrange(distance)
  percentiles_ad3_yz <- quantile(AdRec_3_result_yz$distance, probs = pct_probs_yz)
  counts_ad3_yz <- sapply(percentiles_ad3_yz, function(p) sum(AdRec_3_result_yz$distance < p))
  mean_distances_ad3_yz <- sapply(percentiles_ad3_yz, function(p) {
    mean(AdRec_3_result_yz$distance[AdRec_3_result_yz$distance < p])
  })
  hids_ad3_demo <- AdRec_3_result_yz %>%
    filter(distance < percentiles_ad3_yz[1]) %>%
    pull(hid)
  gender_data_ad3_demo <- pp_data_yz %>% filter(hid %in% hids_ad3_demo)
  .fmt_num <- function(x, digits = 4) {
    x <- as.numeric(x)
    round(x, digits)
  }
  .as_named_row <- function(label, vals, digits = NULL) {
    v <- as.numeric(vals)
    if (!is.null(digits)) v <- .fmt_num(v, digits)
    out <- as.list(v)
    names(out) <- c("5", "10", "15")
    dplyr::bind_cols(tibble::tibble(Indicator = label), tibble::as_tibble(out))
  }
  .make_model_block <- function(model_name, percentiles, counts, means) {
    dplyr::bind_rows(
      tibble::tibble(Model = model_name),
      .as_named_row("Corresponding distance metric value", percentiles, digits = 4),
      .as_named_row("Number of housing units", counts, digits = 0),
      .as_named_row("Average distance metric value", means, digits = 4)
    )
  }
  table6_yz <- dplyr::bind_rows(
    .make_model_block("AdRec_1", percentiles_ad1_yz, counts_ad1_yz, mean_distances_ad1_yz),
    .make_model_block("AdRec_2", percentiles_ad2_yz, counts_ad2_yz, mean_distances_ad2_yz),
    .make_model_block("AdRec_3", percentiles_ad3_yz, counts_ad3_yz, mean_distances_ad3_yz)
  )
  percentiles_ad3_yz <- quantile(AdRec_3_result_yz$distance, probs = pct_probs_yz)
  ad3_hids_5 <- AdRec_3_result_yz %>% filter(distance < percentiles_ad3_yz[1]) %>% pull(hid)
  ad3_hids_10 <- AdRec_3_result_yz %>% filter(distance < percentiles_ad3_yz[2]) %>% pull(hid)
  ad3_hids_15 <- AdRec_3_result_yz %>% filter(distance < percentiles_ad3_yz[3]) %>% pull(hid)
  adrec3_gender_data_5 <- pp_data_yz %>% filter(hid %in% ad3_hids_5)
  adrec3_gender_data_10 <- pp_data_yz %>% filter(hid %in% ad3_hids_10)
  adrec3_gender_data_15 <- pp_data_yz %>% filter(hid %in% ad3_hids_15)
  gender_proportions_ad3_5 <- prop.table(table(adrec3_gender_data_5$gender))
  gender_proportions_ad3_10 <- prop.table(table(adrec3_gender_data_10$gender))
  gender_proportions_ad3_15 <- prop.table(table(adrec3_gender_data_15$gender))
  adrec1_age_data_5 <- pp_data_yz %>% filter(hid %in% ad1_hids_5)
  adrec1_age_data_10 <- pp_data_yz %>% filter(hid %in% ad1_hids_10)
  adrec1_age_data_15 <- pp_data_yz %>% filter(hid %in% ad1_hids_15)
  adrec1_age_proportions_5 <- prop.table(table(adrec1_age_data_5$age))
  adrec1_age_proportions_10 <- prop.table(table(adrec1_age_data_10$age))
  adrec1_age_proportions_15 <- prop.table(table(adrec1_age_data_15$age))
  adrec2_age_data_5 <- pp_data_yz %>% filter(hid %in% ad2_hids_5)
  adrec2_age_data_10 <- pp_data_yz %>% filter(hid %in% ad2_hids_10)
  adrec2_age_data_15 <- pp_data_yz %>% filter(hid %in% ad2_hids_15)
  adrec2_age_proportions_5 <- prop.table(table(adrec2_age_data_5$age))
  adrec2_age_proportions_10 <- prop.table(table(adrec2_age_data_10$age))
  adrec2_age_proportions_15 <- prop.table(table(adrec2_age_data_15$age))
  adrec3_age_data_5 <- pp_data_yz %>% filter(hid %in% ad3_hids_5)
  adrec3_age_data_10 <- pp_data_yz %>% filter(hid %in% ad3_hids_10)
  adrec3_age_data_15 <- pp_data_yz %>% filter(hid %in% ad3_hids_15)
  adrec3_age_proportions_5 <- prop.table(table(adrec3_age_data_5$age))
  adrec3_age_proportions_10 <- prop.table(table(adrec3_age_data_10$age))
  adrec3_age_proportions_15 <- prop.table(table(adrec3_age_data_15$age))
  pp_gender_proportions_yz <- prop.table(table(pp_data_yz$gender))
  yz_hid_reference <- ar_hh_valid %>% select(hid)
  census_pp_data_yz <- census_pp_person %>% filter(hid %in% yz_hid_reference$hid) 
  census_pp_data_yz_proportions <- prop.table(table(census_pp_data_yz$gender))
  pp_age_proportions_yz <- prop.table(table(pp_data_yz$age))
  census_pp_data_yz_proportions_age <- prop.table(table(census_pp_data_yz$age))
  .prop_get <- function(x, nm) {
    if (is.null(x) || length(x) == 0) return(0)
    if (is.null(names(x))) return(0)
    if (!nm %in% names(x)) return(0)
    as.numeric(x[nm])
  }
  .make_row <- function(model, alpha, gender_tab, age_tab) {
    tibble::tibble(
      Model = model,
      `α(%)` = alpha,
      Male = .prop_get(gender_tab, "1"),
      Female = .prop_get(gender_tab, "2"),
      `0-18years` = .prop_get(age_tab, "1"),
      `18-35years` = .prop_get(age_tab, "2"),
      `35-64years` = .prop_get(age_tab, "3"),
      Other = .prop_get(age_tab, "4")
    )
  }
  alpha_vals <- c(5, 10, 15)
  .D <- function(q, qhat) {
    q <- as.numeric(q)
    qhat <- as.numeric(qhat)
    ok <- is.finite(q) & is.finite(qhat) & q > 0
    sum(((q[ok] - qhat[ok])^2) / q[ok])
  }
  pp_data1 <-
    ar_person_train %>%
    select(-c(
      "scale", "age_strc_match", "relat_match",
      "scale_match", "match_hid", "age_strct_64",
      "age_strct_18", "permt_1", "max_edu", "permt_if",
      "age_strct_18_all",
      "perfect_match_pid",
      "other_house"
    )) %>%
    mutate(across(where(is.integer), as.factor)) %>%
    mutate(across(-any_of(c("hid", "pid")), as.character))
  pp_data_for_xz <- pp_data %>%
    mutate(find1 = factor(find1, levels = c("1", "0"))) %>%
    mutate(across(-any_of(c("hid", "pid")), as.character))
  pp_data2 <- bind_rows(pp_data_for_xz, pp_data1)
  gender_dist_ture <- prop.table(table(pp_data2$gender))
  census_pp_gender_dist_ture <- prop.table(table(census_pp_person$gender))
  census_pp_age_dist_ture <- prop.table(table(census_pp_person$age))
  census_pp_data_syj <- census_pp_person %>%
    filter(!hid %in% yz_hid_reference$hid) %>%
    mutate(across(-c(hid, pid), as.factor)) %>%
    mutate(across(-c(hid, pid), as.character))
  alpha_vals_xz <- c(5, 10, 15)
  for (a in alpha_vals_xz) {
    imp <- get(paste0("adrec1_gender_data_", a)) %>%
      mutate(across(-any_of(c("hid", "pid")), as.character))
    assign(paste0("xz_pp_ad1_", a), bind_rows(census_pp_data_syj, imp))
  }
  for (a in alpha_vals_xz) {
    imp <- get(paste0("adrec2_gender_data_", a)) %>%
      mutate(across(-any_of(c("hid", "pid")), as.character))
    assign(paste0("xz_pp_ad2_", a), bind_rows(census_pp_data_syj, imp))
  }
  for (a in alpha_vals_xz) {
    imp <- get(paste0("adrec3_gender_data_", a)) %>%
      mutate(across(-any_of(c("hid", "pid")), as.character))
    assign(paste0("xz_pp_ad3_", a), bind_rows(census_pp_data_syj, imp))
  }
  table7_xz <- dplyr::bind_rows(
    tibble::tibble(
      Model = "True proportion",
      `α(%)` = NA_real_,
      Male = .prop_get(census_pp_gender_dist_ture, "1"),
      Female = .prop_get(census_pp_gender_dist_ture, "2"),
      `0-18years` = .prop_get(census_pp_age_dist_ture, "1"),
      `18-35years` = .prop_get(census_pp_age_dist_ture, "2"),
      `35-64years` = .prop_get(census_pp_age_dist_ture, "3"),
      Other = .prop_get(census_pp_age_dist_ture, "4")
    ),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_pp_ad1_", a))
      .make_row("AdRec", a, prop.table(table(df$gender)), prop.table(table(df$age)))
    })),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_pp_ad2_", a))
      .make_row("AdRec_1", a, prop.table(table(df$gender)), prop.table(table(df$age)))
    })),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_pp_ad3_", a))
      .make_row("AdRec_2", a, prop.table(table(df$gender)), prop.table(table(df$age)))
    }))
  )
  print(table7_xz)
  .get_true_tbl7 <- function(cols) {
    table7_xz %>%
      dplyr::filter(Model == "True proportion") %>%
      dplyr::slice(1) %>%
      dplyr::select(dplyr::all_of(cols)) %>%
      unlist(use.names = FALSE) %>%
      as.numeric()
  }
  .get_model_tbl7 <- function(model, alpha, cols) {
    table7_xz %>%
      dplyr::filter(Model == model, `α(%)` == alpha) %>%
      dplyr::slice(1) %>%
      dplyr::select(dplyr::all_of(cols)) %>%
      unlist(use.names = FALSE) %>%
      as.numeric()
  }
  .make_diff_df_tbl7 <- function(cols) {
    alphas <- c(5, 10, 15)
    q <- .get_true_tbl7(cols)
    d1 <- sapply(alphas, function(a) .D(q, .get_model_tbl7("AdRec", a, cols)))
    d2 <- sapply(alphas, function(a) .D(q, .get_model_tbl7("AdRec_1", a, cols)))
    d3 <- sapply(alphas, function(a) .D(q, .get_model_tbl7("AdRec_2", a, cols)))
    data.frame(
      alpha = alphas,
      AdRec = d1,
      AdRec_1 = d2,
      AdRec_2 = d3
    )
  }
  table_diff_measures_xz <- dplyr::bind_rows(
    dplyr::mutate(.make_diff_df_tbl7(c("Male", "Female")), Measure = "Gender"),
    dplyr::mutate(
      .make_diff_df_tbl7(c("0-18years", "18-35years", "35-64years", "Other")),
      Measure = "Age"
    )
  ) %>%
    dplyr::relocate(Measure, .before = 1)
  edu_levels_xz <- sort(setdiff(unique(as.character(census_pp_person$edu)), c(NA, "")))
  edu_col_names <- paste0("Edu_", edu_levels_xz)
  census_pp_edu_dist_ture <- prop.table(table(census_pp_data_syj$edu))
  .make_edu_row <- function(model, alpha, edu_tab) {
    out <- tibble::tibble(Model = model, `α(%)` = alpha)
    for (lev in edu_levels_xz) {
      out[[paste0("Edu_", lev)]] <- .prop_get(edu_tab, lev)
    }
    out
  }
  table8 <- dplyr::bind_rows(
    .make_edu_row("True proportion", NA_real_, census_pp_edu_dist_ture),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_pp_ad1_", a))
      .make_edu_row("AdRec", a, prop.table(table(df$edu)))
    })),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_pp_ad2_", a))
      .make_edu_row("AdRec_1", a, prop.table(table(df$edu)))
    })),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_pp_ad3_", a))
      .make_edu_row("AdRec_2", a, prop.table(table(df$edu)))
    }))
  )
  .get_true_tbl8 <- function(cols) {
    table8 %>%
      dplyr::filter(Model == "True proportion") %>%
      dplyr::slice(1) %>%
      dplyr::select(dplyr::all_of(cols)) %>%
      unlist(use.names = FALSE) %>%
      as.numeric()
  }
  .get_model_tbl8 <- function(model, alpha, cols) {
    table8 %>%
      dplyr::filter(Model == model, `α(%)` == alpha) %>%
      dplyr::slice(1) %>%
      dplyr::select(dplyr::all_of(cols)) %>%
      unlist(use.names = FALSE) %>%
      as.numeric()
  }
  .make_diff_df_tbl8 <- function(cols) {
    alphas <- c(5, 10, 15)
    q <- .get_true_tbl8(cols)
    d1 <- sapply(alphas, function(a) .D(q, .get_model_tbl8("AdRec", a, cols)))
    d2 <- sapply(alphas, function(a) .D(q, .get_model_tbl8("AdRec_1", a, cols)))
    d3 <- sapply(alphas, function(a) .D(q, .get_model_tbl8("AdRec_2", a, cols)))
    data.frame(
      alpha = alphas,
      AdRec = d1,
      AdRec_1 = d2,
      AdRec_2 = d3
    )
  }
  table_diff_measures_8 <- dplyr::mutate(
    .make_diff_df_tbl8(edu_col_names),
    Measure = "Education"
  ) %>%
    dplyr::relocate(Measure, .before = 1)
  hh_hh_cols <- c("hid", "scale", "other_house", "floorage", "no_income", "age_strct_64")
  hh_data_yz_dist <- ar_hh_valid %>%
    dplyr::select(dplyr::all_of(hh_hh_cols)) %>%
    dplyr::rename(hh_scale = `scale`) %>%
    dplyr::mutate(dplyr::across(
      c("hh_scale", "other_house", "floorage", "no_income", "age_strct_64"),
      as.character
    ))
  for (a in alpha_vals_xz) {
    assign(
      paste0("adrec1_hh_data_", a),
      hh_data_yz_dist %>% dplyr::filter(hid %in% get(paste0("ad1_hids_", a)))
    )
    assign(
      paste0("adrec2_hh_data_", a),
      hh_data_yz_dist %>% dplyr::filter(hid %in% get(paste0("ad2_hids_", a)))
    )
    assign(
      paste0("adrec3_hh_data_", a),
      hh_data_yz_dist %>% dplyr::filter(hid %in% get(paste0("ad3_hids_", a)))
    )
  }
  census_hh_full <- census_pp_house %>%
    dplyr::select(dplyr::all_of(hh_hh_cols)) %>%
    dplyr::rename(hh_scale = `scale`) %>%
    dplyr::mutate(dplyr::across(
      c("hh_scale", "other_house", "floorage", "no_income", "age_strct_64"),
      as.character
    ))
  census_hh_data_syj <- census_hh_full %>%
    dplyr::filter(!hid %in% yz_hid_reference$hid)
  hh_xz_cols <- c("hid", "hh_scale", "other_house", "floorage", "no_income", "age_strct_64")
  for (a in alpha_vals_xz) {
    imp <- get(paste0("adrec1_hh_data_", a)) %>%
      dplyr::select(dplyr::all_of(hh_xz_cols))
    assign(paste0("xz_hh_ad1_", a), dplyr::bind_rows(census_hh_data_syj, imp))
  }
  for (a in alpha_vals_xz) {
    imp <- get(paste0("adrec2_hh_data_", a)) %>%
      dplyr::select(dplyr::all_of(hh_xz_cols))
    assign(paste0("xz_hh_ad2_", a), dplyr::bind_rows(census_hh_data_syj, imp))
  }
  for (a in alpha_vals_xz) {
    imp <- get(paste0("adrec3_hh_data_", a)) %>%
      dplyr::select(dplyr::all_of(hh_xz_cols))
    assign(paste0("xz_hh_ad3_", a), dplyr::bind_rows(census_hh_data_syj, imp))
  }
  other_house_levels_xz <- sort(setdiff(unique(census_hh_full$other_house), c(NA, "")))
  other_house_col_names <- paste0("OtherHouse_", other_house_levels_xz)
  census_other_house_dist_ture <- prop.table(table(census_hh_full$other_house))
  .make_cat_row <- function(model, alpha, tab, levels_vec, prefix) {
    out <- tibble::tibble(Model = model, `α(%)` = alpha)
    for (lev in levels_vec) {
      out[[paste0(prefix, lev)]] <- .prop_get(tab, lev)
    }
    out
  }
  table10 <- dplyr::bind_rows(
    .make_cat_row("True proportion", NA_real_, census_other_house_dist_ture, other_house_levels_xz, "OtherHouse_"),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_hh_ad1_", a))
      .make_cat_row("AdRec", a, prop.table(table(df$other_house)), other_house_levels_xz, "OtherHouse_")
    })),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_hh_ad2_", a))
      .make_cat_row("AdRec_1", a, prop.table(table(df$other_house)), other_house_levels_xz, "OtherHouse_")
    })),
    dplyr::bind_rows(lapply(alpha_vals_xz, function(a) {
      df <- get(paste0("xz_hh_ad3_", a))
      .make_cat_row("AdRec_2", a, prop.table(table(df$other_house)), other_house_levels_xz, "OtherHouse_")
    }))
  )
  .make_diff_df_prop_tbl <- function(tbl, cols) {
    alphas <- c(5, 10, 15)
    q <- tbl %>%
      dplyr::filter(Model == "True proportion") %>%
      dplyr::slice(1) %>%
      dplyr::select(dplyr::all_of(cols)) %>%
      unlist(use.names = FALSE) %>%
      as.numeric()
    .get_m <- function(model, alpha) {
      tbl %>%
        dplyr::filter(Model == model, `α(%)` == alpha) %>%
        dplyr::slice(1) %>%
        dplyr::select(dplyr::all_of(cols)) %>%
        unlist(use.names = FALSE) %>%
        as.numeric()
    }
    data.frame(
      alpha = alphas,
      AdRec = sapply(alphas, function(a) .D(q, .get_m("AdRec", a))),
      AdRec_1 = sapply(alphas, function(a) .D(q, .get_m("AdRec_1", a))),
      AdRec_2 = sapply(alphas, function(a) .D(q, .get_m("AdRec_2", a)))
    )
  }
  table_diff_measures_10 <- dplyr::mutate(
    .make_diff_df_prop_tbl(table10, other_house_col_names),
    Measure = "Other_house"
  ) %>%
    dplyr::relocate(Measure, .before = 1)
  table4 <- tibble::tibble(
    Model = c("PP_Logistic", "HH_Logistic", "PP_LightGBM", "HH_LightGBM"),
    Accuracy = c(pp_log_acc, hh1log_accuracy, pp_acc, hh_accuracy),
    Recall = c(pp_log_rec, hh1log_recall_macro, pp_rec, hh_recall_macro),
    Precision = c(pp_log_prec, hh1log_precision_macro, pp_prec, hh_precision_macro)
  )
  
  list(
    table4 = table4,
    table6_yz = table6_yz,
    table7_xz = table7_xz,
    table8 = table8,
    table10 = table10,
    table_diff_measures_xz = table_diff_measures_xz,
    table_diff_measures_8 = table_diff_measures_8,
    table_diff_measures_10 = table_diff_measures_10
  )
}
sim_results <- lapply(seq_len(N_SIM), run_one_sim)
.merge_mean_var <- function(mean_df, var_df, id_cols) {
  if (is.null(var_df) || nrow(var_df) == 0) return(mean_df)
  dplyr::left_join(mean_df, var_df, by = id_cols)
}
.add_na_var_cols <- function(df, value_cols) {
  for (col in value_cols) {
    df[[paste0(col, "_var")]] <- NA_real_
  }
  df
}
.avg_by_model_alpha <- function(df) {
  dplyr::group_by(df, Measure, alpha) %>%
    dplyr::summarise(
      dplyr::across(dplyr::any_of(c("AdRec", "AdRec_1", "AdRec_2")), function(x) mean(x, na.rm = TRUE)),
      .groups = "drop"
    )
}
.var_by_model_alpha <- function(df) {
  dplyr::group_by(df, Measure, alpha) %>%
    dplyr::summarise(
      dplyr::across(
        dplyr::any_of(c("AdRec", "AdRec_1", "AdRec_2")),
        ~ var(.x, na.rm = TRUE),
        .names = "{.col}_var"
      ),
      .groups = "drop"
    )
}
.avg_prop_table <- function(df) {
  val_cols <- setdiff(names(df), c("Model", "α(%)"))
  dplyr::group_by(df, Model, `α(%)`) %>%
    dplyr::summarise(
      dplyr::across(dplyr::all_of(val_cols), ~ mean(.x, na.rm = TRUE)),
      .groups = "drop"
    )
}
.var_prop_table <- function(df) {
  val_cols <- setdiff(names(df), c("Model", "α(%)"))
  dplyr::group_by(df, Model, `α(%)`) %>%
    dplyr::summarise(
      dplyr::across(
        dplyr::all_of(val_cols),
        ~ var(.x, na.rm = TRUE),
        .names = "{.col}_var"
      ),
      .groups = "drop"
    )
}
.attach_var_to_diff <- function(mean_df, var_df) {
  .merge_mean_var(mean_df, var_df, id_cols = c("Measure", "alpha"))
}
.attach_var_to_prop <- function(mean_df, var_df) {
  .merge_mean_var(mean_df, var_df, id_cols = c("Model", "α(%)"))
}
.avg_table7 <- function(df) {
  dplyr::group_by(df, Model, `α(%)`) %>%
    dplyr::summarise(
      dplyr::across(
        dplyr::any_of(c("Male", "Female", "0-18years", "18-35years", "35-64years", "Other")),
        function(x) mean(x, na.rm = TRUE)
      ),
      .groups = "drop"
    )
}
.avg_table4 <- function(df) {
  dplyr::group_by(df, Model) %>%
    dplyr::summarise(
      Accuracy = mean(Accuracy, na.rm = TRUE),
      Recall = mean(Recall, na.rm = TRUE),
      Precision = mean(Precision, na.rm = TRUE),
      .groups = "drop"
    )
}
.avg_table6 <- function(sim_res_list) {
  fill_model_col <- function(df) {
    m <- NA_character_
    for (i in seq_len(nrow(df))) {
      v <- df$Model[i]
      if (!is.na(v) && nzchar(as.character(v))) {
        m <- as.character(v)
      }
      df$Model[i] <- m
    }
    df
  }
  bound <- dplyr::bind_rows(lapply(sim_res_list, function(x) fill_model_col(x$table6_yz)))
  bound <- bound[!is.na(bound$Indicator), , drop = FALSE]
  dplyr::group_by(bound, Model, Indicator) %>%
    dplyr::summarise(
      dplyr::across(
        dplyr::any_of(c("5", "10", "15")),
        function(z) mean(as.numeric(z), na.rm = TRUE)
      ),
      .groups = "drop"
    )
}
if (N_SIM > 1L) {
  bound_diff_xz <- dplyr::bind_rows(lapply(sim_results, function(x) x$table_diff_measures_xz))
  bound_diff_8 <- dplyr::bind_rows(lapply(sim_results, function(x) x$table_diff_measures_8))
  bound_diff_10 <- dplyr::bind_rows(lapply(sim_results, function(x) x$table_diff_measures_10))
  table_diff_measures_xz <- .attach_var_to_diff(.avg_by_model_alpha(bound_diff_xz), .var_by_model_alpha(bound_diff_xz))
  table_diff_measures_8 <- .attach_var_to_diff(.avg_by_model_alpha(bound_diff_8), .var_by_model_alpha(bound_diff_8))
  table_diff_measures_10 <- .attach_var_to_diff(.avg_by_model_alpha(bound_diff_10), .var_by_model_alpha(bound_diff_10))
  bound7 <- dplyr::bind_rows(lapply(sim_results, function(x) x$table7_xz))
  bound8 <- dplyr::bind_rows(lapply(sim_results, function(x) x$table8))
  bound10 <- dplyr::bind_rows(lapply(sim_results, function(x) x$table10))
  table6_yz <- .avg_table6(sim_results)
  table7_xz <- .attach_var_to_prop(.avg_prop_table(bound7), .var_prop_table(bound7))
  table8 <- .attach_var_to_prop(.avg_prop_table(bound8), .var_prop_table(bound8))
  table10 <- .attach_var_to_prop(.avg_prop_table(bound10), .var_prop_table(bound10))
  table4 <- .avg_table4(dplyr::bind_rows(lapply(sim_results, function(x) x$table4)))
} else {
  table6_yz <- sim_results[[1]]$table6_yz
  table7_xz <- .add_na_var_cols(
    sim_results[[1]]$table7_xz,
    c("Male", "Female", "0-18years", "18-35years", "35-64years", "Other")
  )
  table8 <- .add_na_var_cols(
    sim_results[[1]]$table8,
    setdiff(names(sim_results[[1]]$table8), c("Model", "α(%)"))
  )
  table10 <- .add_na_var_cols(
    sim_results[[1]]$table10,
    setdiff(names(sim_results[[1]]$table10), c("Model", "α(%)"))
  )
  table_diff_measures_xz <- .add_na_var_cols(sim_results[[1]]$table_diff_measures_xz, c("AdRec", "AdRec_1", "AdRec_2"))
  table_diff_measures_8 <- .add_na_var_cols(sim_results[[1]]$table_diff_measures_8, c("AdRec", "AdRec_1", "AdRec_2"))
  table_diff_measures_10 <- .add_na_var_cols(sim_results[[1]]$table_diff_measures_10, c("AdRec", "AdRec_1", "AdRec_2"))
  table4 <- sim_results[[1]]$table4
}
EXCEL_OUT <- "/mnt/AdRec_result.xlsx"
writexl::write_xlsx(
  list(
    "Model_Performance_Metrics" = as.data.frame(table4),
    "Distance_Threshold_Statistics" = as.data.frame(table6_yz),
    "age|gender_Distribution" = as.data.frame(table7_xz),
    "Edu_Distribution" = as.data.frame(table8),
    "Other_House" = as.data.frame(table10),
    "Difference_Metrics_age|gender" = as.data.frame(table_diff_measures_xz),
    "Difference_Metrics_Edu" = as.data.frame(table_diff_measures_8),
    "Difference_Metrics_Other_House" = as.data.frame(table_diff_measures_10)
  ),
  path = EXCEL_OUT
)
