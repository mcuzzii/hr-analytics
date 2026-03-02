# Load package for the %>% pipe operator.
library (magrittr)

# Set the working directory to wherever this .R script is located.
current_path = rstudioapi::getActiveDocumentContext()$path 
setwd(dirname(current_path))

# Load the training dataset.
hranalytics <- read.csv("aug_train.csv",
                        na.strings = c("", "NA"))

# Consolidate data types
hranalytics <- hranalytics %>%
  dplyr::mutate(city_development_index = as.numeric(city_development_index),
                gender = as.factor(gender),
                relevent_experience = as.factor(relevent_experience),
                enrolled_university = factor(enrolled_university,
                                             levels = c("no_enrollment",
                                                        "Part time course",
                                                        "Full time course")),
                education_level = factor(education_level,
                                         levels = c("Primary School",
                                                    "High School",
                                                    "Graduate",
                                                    "Masters",
                                                    "Phd")),
                major_discipline = as.factor(major_discipline),
                experience = factor(experience,
                                    levels = c("<1", "1", "2", "3", "4", "5",
                                               "6", "7", "8", "9", "10", "11",
                                               "12", "13", "14", "15", "16",
                                               "17", "18", "19", "20", ">20")),
                company_size = factor(company_size,
                                      levels = c("<10",
                                                 "10/49",
                                                 "50-99",
                                                 "100-500",
                                                 "500-999",
                                                 "1000-4999",
                                                 "5000-9999",
                                                 "10000+")),
                company_type = as.factor(company_type),
                last_new_job = factor(last_new_job,
                                      levels = c("never", "1", "2",
                                                 "3", "4", ">4")),
                training_hours = as.numeric(training_hours),
                target = as.factor(target))

# Study overall missingness
is.na(hranalytics) %>%
  data.frame() %>%
  tidyr::gather(key = "variable", value = "missing") %>%
  dplyr::group_by(variable, missing) %>%
  dplyr::summarise(n = dplyr::n()) %>%
  dplyr::mutate(percent_missing = n / sum(n)) %>%
  subset(missing) %>%
  dplyr::select(variable, percent_missing)

# Study missingness correlations
naniar::gg_miss_upset(hranalytics, nsets=8)

# Study missingness mechanisms
ggpubr::ggarrange(naniar::gg_miss_fct(x = hranalytics %>%
                                        dplyr::mutate(city_development_index = cut(city_development_index,
                                                                                   breaks = 10)),
                                      fct = city_development_index),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = gender),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = relevent_experience),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = enrolled_university),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = education_level),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = major_discipline),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = experience),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = company_size),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = company_type),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = last_new_job),
                  naniar::gg_miss_fct(x = hranalytics %>%
                                        dplyr::mutate(training_hours = cut(training_hours,
                                                                           breaks = 10)),
                                      fct = training_hours),
                  naniar::gg_miss_fct(x = hranalytics,
                                      fct = target),
                  ncol = 3,
                  nrow = 4,
                  widths = c(1.15, 1))

# Examine missingness of major_discipline as explained by education_level
hranalytics %>%
  dplyr::group_by(education_level, major_discipline) %>%
  dplyr::summarise(n = dplyr::n()) %>%
  print(n = 50)

hranalytics[hranalytics$education_level %in% c("Primary School", "High School"), "major_discipline"] <- "No Major"

# Plot city
ggplot2::ggplot(hranalytics %>%
            dplyr::group_by(city) %>%
            dplyr::summarise(frequency = dplyr::n()),
          ggplot2::aes(x = reorder(city, frequency), y = frequency, fill = city)) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::xlab("city") +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.8) +
  ggplot2::theme_classic() +
  ggplot2::theme(legend.position = "none")

hranalytics <- hranalytics %>%
  dplyr::select(-c("enrollee_id", "city"))

# Plot gender, education_level, enrolled_university, major_discipline
ggpubr::ggarrange(ggplot2::ggplot(hranalytics %>%
                                    dplyr::group_by(gender) %>%
                                    dplyr::summarise(n = dplyr::n()) %>%
                                    tidyr::drop_na(),
                                  ggplot2::aes(x = gender, y = n, fill = gender)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ggplot2::ggplot(hranalytics %>%
                           dplyr::group_by(education_level) %>%
                           dplyr::summarise(n = dplyr::n()) %>%
                           tidyr::drop_na(),
                         ggplot2::aes(x = education_level, y = n, fill = education_level)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ggplot2::ggplot(hranalytics %>%
                                    dplyr::group_by(enrolled_university) %>%
                                    dplyr::summarise(n = dplyr::n()) %>%
                                    tidyr::drop_na(),
                                  ggplot2::aes(x = enrolled_university, y = n, fill = enrolled_university)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ggplot2::ggplot(hranalytics %>%
                                    dplyr::group_by(major_discipline) %>%
                                    dplyr::summarise(n = dplyr::n()) %>%
                                    tidyr::drop_na(),
                                  ggplot2::aes(x = major_discipline, y = n, fill = major_discipline)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ncol = 2,
                  nrow = 2,
                  widths = c(1, 1))

# Plot city_development_index, relevent_experience, experience, and training_hours
ggpubr::ggarrange(ggplot2::ggplot(hranalytics,
                                  ggplot2::aes(x = city_development_index)) +
                    ggplot2::geom_histogram(binwidth=0.02, fill="#414487FF") +
                    ggplot2::theme_classic() +
                    ggplot2::theme(legend.position = "none"),
                  ggplot2::ggplot(hranalytics %>%
                           dplyr::group_by(relevent_experience) %>%
                           dplyr::summarise(n = dplyr::n()) %>%
                           tidyr::drop_na(),
                         ggplot2::aes(x = relevent_experience, y = n, fill = relevent_experience)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ggplot2::ggplot(hranalytics %>%
                                    dplyr::group_by(experience) %>%
                                    dplyr::summarise(n = dplyr::n()) %>%
                                    tidyr::drop_na(),
                                  ggplot2::aes(x = experience, y = n, fill = experience)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ggplot2::ggplot(hranalytics,
                                  ggplot2::aes(x = training_hours)) +
                    ggplot2::geom_histogram(binwidth=10, fill="#21908CFF") +
                    ggplot2::theme_classic() +
                    ggplot2::theme(legend.position = "none"),
                  ncol = 2,
                  nrow = 2,
                  widths = c(1, 1))

# Plot company_size and company_type
ggpubr::ggarrange(ggplot2::ggplot(hranalytics %>%
                           dplyr::group_by(company_type) %>%
                           dplyr::summarise(n = dplyr::n()) %>%
                           tidyr::drop_na(),
                         ggplot2::aes(x = company_type, y = n, fill = company_type)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ggplot2::ggplot(hranalytics %>%
                                    dplyr::group_by(company_size) %>%
                                    dplyr::summarise(n = dplyr::n()) %>%
                                    tidyr::drop_na(),
                                  ggplot2::aes(x = company_size, y = n, fill = company_size)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ggplot2::ggplot(hranalytics %>%
                                    dplyr::group_by(last_new_job) %>%
                                    dplyr::summarise(n = dplyr::n()) %>%
                                    tidyr::drop_na(),
                                  ggplot2::aes(x = last_new_job, y = n, fill = last_new_job)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::theme_classic() +
                    ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
                    ggplot2::theme(legend.position = "none") +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                                       hjust = 1)),
                  ncol = 3,
                  nrow = 1)

# Plot target
ggplot2::ggplot(hranalytics %>%
                  dplyr::group_by(target) %>%
                  dplyr::summarise(proportion = dplyr::n() / nrow(hranalytics)),
                ggplot2::aes(x = target,
                             y = proportion,
                             fill = target)) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::coord_flip() +
  ggplot2::theme_classic() +
  ggplot2::scale_fill_viridis_d(begin = 0.3, end = 0.6) +
  ggplot2::theme(legend.position = "none")

# Plot correlation matrix
mixed_assoc = function(df, cor_method="spearman", adjust_cramersv_bias=TRUE){
  df_comb = expand.grid(names(df), names(df),  stringsAsFactors = F) %>% purrr::set_names(nm = c("X1", "X2"))
  
  is_nominal = function(x) class(x) %in% c("factor", "character")
  # https://community.rstudio.com/t/why-is-purr-is-numeric-deprecated/3559
  # https://github.com/r-lib/rlang/issues/781
  is_numeric <- function(x) { is.integer(x) || is.double(x)}
  
  f = function(xName,yName) {
    x =  dplyr::pull(df, xName)
    y =  dplyr::pull(df, yName)
    
    result = if(is_nominal(x) && is_nominal(y)){
      # use bias corrected cramersV as described in https://rdrr.io/cran/rcompanion/man/cramerV.html
      cv = rcompanion::cramerV(as.character(x), as.character(y), bias.correct = adjust_cramersv_bias)
      data.frame(xName, yName, assoc=cv, type="cramersV")
      
    }else if(is_numeric(x) && is_numeric(y)){
      correlation = cor(x, y, method=cor_method, use="complete.obs")
      data.frame(xName, yName, assoc=correlation, type="correlation")
      
    }else if(is_numeric(x) && is_nominal(y)){
      # from https://stats.stackexchange.com/questions/119835/correlation-between-a-nominal-iv-and-a-continuous-dv-variable/124618#124618
      r_squared = summary(lm(x ~ y))$r.squared
      data.frame(xName, yName, assoc=sqrt(r_squared), type="anova")
      
    }else if(is_nominal(x) && is_numeric(y)){
      r_squared = summary(lm(y ~x))$r.squared
      data.frame(xName, yName, assoc=sqrt(r_squared), type="anova")
      
    }else {
      warning(paste("unmatched column type combination: ", class(x), class(y)))
    }
    
    # finally add complete obs number and ratio to table
    result %>% dplyr::mutate(complete_obs_pairs=sum(!is.na(x) & !is.na(y)), complete_obs_ratio=complete_obs_pairs/length(x)) %>% dplyr::rename(x=xName, y=yName)
  }
  
  # apply function to each variable combination
  purrr::map2_df(df_comb$X1, df_comb$X2, f)
}
mixed_assoc(hranalytics) %>%
  ggplot2::ggplot(ggplot2::aes(x,y,fill=assoc))+
  ggplot2::geom_tile()+
  ggplot2::geom_text(ggplot2::aes(x,y,label=round(assoc, 2)), color="white", size=3)+
  viridis::scale_fill_viridis() +
  ggplot2::theme_classic() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                     hjust = 1))

# Set seed so the train/test split is reproducible.
set.seed(101)
sample <- sample.int(n = nrow(hranalytics),
                     size = floor(.75 * nrow(hranalytics)),
                     replace = F)
ignore_vect = !(1:nrow(hranalytics) %in% sample)
train <- hranalytics[sample, ]
test  <- hranalytics[-sample, ]

to_impute <- hranalytics

# Impute the data
impute_obj <- mice::futuremice(to_impute,
                         m = 20,
                         method = "rf",
                         ignore = ignore_vect,
                         maxit = 20,
                         n.core = 6)

# Split into test, train, apply SMOTE-NC
# to training data and save the balanced imputed datasets.
train_dfs <- list()
test_dfs <- list()
for (i in 1:20) {
  train_dfs[[i]] <- themis::smotenc(df = mice::complete(impute_obj, i)[sample, ],
                                    var = "target")
  test_dfs[[i]] <- mice::complete(impute_obj, i)[-sample, ]
  write.csv(train_dfs[[i]],
            paste(c("Imputes/",
                    paste(c("imp_df", i),
                          collapse = ""),
                    ".csv"),
                  collapse = ""))
  write.csv(test_dfs[[i]],
            paste(c("Test/",
                    paste(c("test", i),
                          collapse = ""),
                    ".csv"),
                  collapse = ""))
}
for (i in 1:20) {
 train_dfs[[i]] <- read.csv(paste(c("Imputes/imp_df", i, ".csv"), collapse = "")) %>%
   dplyr::select(-X) %>%
   dplyr::mutate(city_development_index = as.numeric(city_development_index),
                 gender = as.factor(gender),
                 relevent_experience = as.factor(relevent_experience),
                 enrolled_university = factor(enrolled_university,
                                              levels = c("no_enrollment",
                                                         "Part time course",
                                                         "Full time course")),
                 education_level = factor(education_level,
                                          levels = c("Primary School",
                                                     "High School",
                                                     "Graduate",
                                                     "Masters",
                                                     "Phd")),
                 major_discipline = as.factor(major_discipline),
                 experience = factor(experience,
                                     levels = c("<1", "1", "2", "3", "4", "5",
                                                "6", "7", "8", "9", "10", "11",
                                                "12", "13", "14", "15", "16",
                                                "17", "18", "19", "20", ">20")),
                 company_size = factor(company_size,
                                       levels = c("<10",
                                                  "10/49",
                                                  "50-99",
                                                  "100-500",
                                                  "500-999",
                                                  "1000-4999",
                                                  "5000-9999",
                                                  "10000+")),
                 company_type = as.factor(company_type),
                 last_new_job = factor(last_new_job,
                                       levels = c("never", "1", "2",
                                                  "3", "4", ">4")),
                 training_hours = as.numeric(training_hours),
                 target = as.factor(target))
 test_dfs[[i]] <- read.csv(paste(c("Test/test", i, ".csv"), collapse = "")) %>%
   dplyr::select(-X) %>%
   dplyr::mutate(city_development_index = as.numeric(city_development_index),
                 gender = as.factor(gender),
                 relevent_experience = as.factor(relevent_experience),
                 enrolled_university = factor(enrolled_university,
                                              levels = c("no_enrollment",
                                                         "Part time course",
                                                         "Full time course")),
                 education_level = factor(education_level,
                                          levels = c("Primary School",
                                                     "High School",
                                                     "Graduate",
                                                     "Masters",
                                                     "Phd")),
                 major_discipline = as.factor(major_discipline),
                 experience = factor(experience,
                                     levels = c("<1", "1", "2", "3", "4", "5",
                                                "6", "7", "8", "9", "10", "11",
                                                "12", "13", "14", "15", "16",
                                                "17", "18", "19", "20", ">20")),
                 company_size = factor(company_size,
                                       levels = c("<10",
                                                  "10/49",
                                                  "50-99",
                                                  "100-500",
                                                  "500-999",
                                                  "1000-4999",
                                                  "5000-9999",
                                                  "10000+")),
                 company_type = as.factor(company_type),
                 last_new_job = factor(last_new_job,
                                       levels = c("never", "1", "2",
                                                  "3", "4", ">4")),
                 training_hours = as.numeric(training_hours),
                 target = as.factor(target))
}

# Fit the models

encoded_train <- list()
encoded_test <- list()

for (i in 1:20) {
  encoded_train[[i]] <- train_dfs[[i]] %>%
    dplyr::mutate(city_development_index = city_development_index %>%
                    scales::rescale(to = c(0, 1)),
                  enrolled_university = as.numeric(enrolled_university) %>%
                    scales::rescale(to = c(0, 1)),
                  education_level = as.numeric(education_level) %>%
                    scales::rescale(to = c(0, 1)),
                  experience = as.numeric(experience) %>%
                    scales::rescale(to = c(0, 1)),
                  company_size = as.numeric(company_size) %>%
                    scales::rescale(to = c(0, 1)),
                  last_new_job = as.numeric(last_new_job) %>%
                    scales::rescale(to = c(0, 1)),
                  training_hours = training_hours %>%
                    scales::rescale(to = c(0, 1)),
                  target = as.numeric(target) %>%
                    scales::rescale(to = c(0, 1))) %>%
    fastDummies::dummy_cols(remove_first_dummy = TRUE) %>%
    dplyr::select(-c(gender, relevent_experience, major_discipline,
                     company_type)) %>%
    dplyr::mutate(target = as.factor(target))
  encoded_test[[i]] <- test_dfs[[i]] %>%
    dplyr::mutate(city_development_index = city_development_index %>%
                    scales::rescale(to = c(0, 1)),
                  enrolled_university = as.numeric(enrolled_university) %>%
                    scales::rescale(to = c(0, 1)),
                  education_level = as.numeric(education_level) %>%
                    scales::rescale(to = c(0, 1)),
                  experience = as.numeric(experience) %>%
                    scales::rescale(to = c(0, 1)),
                  company_size = as.numeric(company_size) %>%
                    scales::rescale(to = c(0, 1)),
                  last_new_job = as.numeric(last_new_job) %>%
                    scales::rescale(to = c(0, 1)),
                  training_hours = training_hours %>%
                    scales::rescale(to = c(0, 1)),
                  target = as.numeric(target) %>%
                    scales::rescale(to = c(0, 1))) %>%
    fastDummies::dummy_cols(remove_first_dummy = TRUE) %>%
    dplyr::select(-c(gender, relevent_experience, major_discipline,
                     company_type)) %>%
    dplyr::mutate(target = as.factor(target))
}

library(foreach)
library(doParallel)
library(randomForest)
library(naivebayes)
registerDoParallel(12)

rfmodels <- foreach (i = 1:20) %dopar% {
  return(randomForest::randomForest(formula = target ~ .,
                                    data = train_dfs[[i]],
                                    nodesize = 128,
                                    sampsize = round(nrow(train_dfs[[1]]) * 0.64)))
}

logmodels <- foreach (i = 1:20) %dopar% {
  return(glm(formula = target ~ ., data = train_dfs[[i]], family = binomial))
}

nbmodels <- list()
for (i in 1:20) {
  nbmodels[[i]] <- naivebayes::naive_bayes(target ~ ., data = train_dfs[[i]], usekernel = TRUE)
}

# Determine the best gamma and cost values for SVM
tuning <- tune(svm, target~., data = encoded_train[[1]],
               ranges = list(gamma = 2^(-1:3), cost = 2^(0:4)),
               tunecontrol = tune.control(sampling = "fix")
)
svmmodels <- foreach (i = 1:20) %dopar% {
  return(e1071::svm(formula = target ~ .,
                    data = encoded_train[[i]],
                    gamma = 4,
                    cost = 2,
                    probability = TRUE))
}

# Determine best k
for (l in 1:100) {
  exampleknn <- test_dfs[[1]] %>%
    dplyr::mutate(preds = class::knn(train = encoded_train[[1]] %>% dplyr::select(-target),
                                     test = encoded_test[[1]] %>% dplyr::select(-target),
                                     cl = encoded_train[[1]]$target,
                                     k = l * 2 - 1,
                                     prob = FALSE),
                  acc = target == preds)
  print(paste(c("k = ", l * 2 - 1, ": ", sum(exampleknn$acc) / nrow(exampleknn)), collapse = ""))
}

# Evaluate Random Forest
rfpreds <- foreach (i = 1:400) %dopar% {
  model_index <- ceiling(i / 20)
  df_index <- i - floor((i - 1) / 20) * 20
  return(predict(rfmodels[[model_index]], test_dfs[[df_index]], type = "prob")[, "1"])
}
rfpreds <- as.data.frame(rfpreds)
rfperf <- ROCR::performance(ROCR::prediction(apply(rfpreds, 1, mean),
                                             test_dfs[[1]]$target),
                            "tpr", "fpr")
rfauc <- ROCR::performance(ROCR::prediction(apply(rfpreds, 1, mean),
                                            test_dfs[[1]]$target),
                           "auc")
rfauc@y.values[[1]]
plot(rfperf)


# Evaluate Logistic Regression
logpreds <- list()
for (i in 1:400) {
  model_index <- ceiling(i / 20)
  df_index <- i - floor((i - 1) / 20) * 20
  logpreds[[i]] <- predict(logmodels[[model_index]], test_dfs[[df_index]], type = "response")
}
logpreds <- as.data.frame(logpreds)
logperf <- ROCR::performance(ROCR::prediction(apply(logpreds, 1, mean),
                                             test_dfs[[1]]$target),
                            "tpr", "fpr")
logauc <- ROCR::performance(ROCR::prediction(apply(logpreds, 1, mean),
                                              test_dfs[[1]]$target),
                             "auc")
logauc@y.values[[1]]
plot(logperf)

# Evaluate Naive Bayes
nbpreds <- list()
for (i in 1:400) {
  model_index <- ceiling(i / 20)
  df_index <- i - floor((i - 1) / 20) * 20
  nbpreds[[i]] <- predict(nbmodels[[model_index]], test_dfs[[df_index]] %>%
                            dplyr::select(-target), type = "prob")[, "1"]
}
nbpreds <- as.data.frame(nbpreds)
nbperf <- ROCR::performance(ROCR::prediction(apply(nbpreds, 1, mean),
                                              test_dfs[[1]]$target),
                             "tpr", "fpr")
nbauc <- ROCR::performance(ROCR::prediction(apply(nbpreds, 1, mean),
                                             test_dfs[[1]]$target),
                            "auc")
nbauc@y.values[[1]]
plot(nbperf)

# Evaluate SVM
svmpreds <- foreach (i = 1:400) %dopar% {
  model_index <- ceiling(i / 20)
  df_index <- i - floor((i - 1) / 20) * 20
  return(as.numeric(predict(svmmodels[[model_index]], encoded_test[[df_index]])) - 1)
}
svmpreds <- as.data.frame(svmpreds)
svmperf <- ROCR::performance(ROCR::prediction(apply(svmpreds, 1, mean),
                                             encoded_test[[1]]$target),
                            "tpr", "fpr")
svmauc <- ROCR::performance(ROCR::prediction(apply(svmpreds, 1, mean),
                                            encoded_test[[1]]$target),
                           "auc")
svmauc@y.values[[1]]
plot(svmperf)

# Evaluate kNN
knnpreds <- foreach (i = 1:400) %dopar% {
  model_index <- ceiling(i / 20)
  df_index <- i - floor((i - 1) / 20) * 20
  return(attr(class::knn(train = encoded_train[[model_index]] %>% dplyr::select(-target),
                         test = encoded_test[[df_index]] %>% dplyr::select(-target),
                         cl = encoded_train[[model_index]]$target,
                         k = 181,
                         prob = TRUE), "prob"))
}
knnpreds <- as.data.frame(knnpreds)
knnperf <- ROCR::performance(ROCR::prediction(apply(knnpreds, 1, mean),
                                              encoded_test[[1]]$target),
                             "tpr", "fpr")
knnauc <- ROCR::performance(ROCR::prediction(apply(knnpreds, 1, mean),
                                             encoded_test[[1]]$target),
                            "auc")
knnauc@y.values[[1]]
plot(knnperf)

# Show thresholds of random forest
thresholds <- data.frame(thres = rfperf@alpha.values[[1]],
           fpr = rfperf@x.values[[1]],
           tpr = rfperf@y.values[[1]])

thresholds %>% dplyr::filter(tpr > 0.71 & tpr < 0.75)

thresholds[2061, ]

#Deploy the chosen model with the chosen threshold
final_preds <- data.frame(trueval = test_dfs[[1]]$target,
           predval = as.integer(apply(rfpreds, 1, mean) >= thresholds[2061, "thres"]))

# Display overall accuracy
sum((final_preds %>%
      dplyr::mutate(acc = trueval == predval))$acc) / nrow(test_dfs[[1]])

caret::confusionMatrix(as.factor(final_preds$predval), as.factor(final_preds$trueval))

# Plot city_development_index vs target
ggplot2::ggplot(hranalytics,
                ggplot2::aes(x = city_development_index,
                             fill = target)) +
  ggplot2::geom_histogram(binwidth=0.02) +
  ggplot2::theme_classic() +
  ggplot2::facet_wrap(~ target, ncol = 1) +
  ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5)

# Plot experience vs target
ggplot2::ggplot(hranalytics %>%
                  dplyr::group_by(target, experience) %>%
                  dplyr::summarise(n = dplyr::n()) %>%
                  tidyr::drop_na(),
                ggplot2::aes(x = experience, y = n, fill = target)) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::theme_classic() +
  ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
  ggplot2::facet_wrap(~ target, ncol = 1) +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                     hjust = 1))

# Plot training_hours vs target
ggplot2::ggplot(hranalytics,
                ggplot2::aes(x = training_hours,
                             fill = target)) +
  ggplot2::geom_histogram(binwidth=5) +
  ggplot2::theme_classic() +
  ggplot2::facet_wrap(~ target, ncol = 1) +
  ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5)

# Plot enrolled_university vs target
ggplot2::ggplot(hranalytics %>%
                  dplyr::group_by(target, enrolled_university) %>%
                  dplyr::summarise(n = dplyr::n()) %>%
                  tidyr::drop_na(),
                ggplot2::aes(x = enrolled_university, y = n, fill = target)) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::theme_classic() +
  ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
  ggplot2::facet_wrap(~ target, ncol = 1) +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                     hjust = 1))

# Plot relevent_experience vs target
ggplot2::ggplot(hranalytics %>%
                  dplyr::group_by(target, relevent_experience) %>%
                  dplyr::summarise(n = dplyr::n()) %>%
                  tidyr::drop_na(),
                ggplot2::aes(x = relevent_experience, y = n, fill = target)) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::theme_classic() +
  ggplot2::scale_fill_viridis_d(begin = 0.2, end = 0.5) +
  ggplot2::facet_wrap(~ target, ncol = 1) +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30,
                                                     hjust = 1))
