# this function houses the code to train the random forest model on the ads data, taken from Hanjo's lecture

train_rf <- function(df){

    pacman::p_load(tidymodels, ranger)

    set.seed(123)

    ads_split <- initial_split(df, strata = job_gender)
    ads_train <- training(ads_split)
    ads_folds <- vfold_cv(ads_train, v = 5)

    # Feature engineering

    ads_rec <- recipe(job_gender ~ ., data = ads_train) %>%
        step_normalize(all_numeric_predictors())

    # model

    ads_model <- rand_forest(mtry = tune(),
                             min_n = tune(),
                             trees = 100) %>%
        set_engine("ranger") %>%
        set_mode("classification")

    # workflow

    ads_wf <- workflow() %>%
        add_model(ads_model) %>%
        add_recipe(ads_rec)

    param_final <- extract_parameter_set_dials(ads_model) %>%
        finalize(ads_train)

    # normal tuning
    set.seed(123)

    grid_vals <- grid_regular(param_final, levels = 5)

    ads_grid <- tune_grid(
        ads_wf,
        resamples = ads_folds,
        grid = grid_vals,
        metrics = metric_set(accuracy),
        control = control_grid(save_pred = T)
    )

    final_model <- ads_grid %>%
        select_best(metric = "accuracy") %>%
        finalize_workflow(ads_wf, .) %>%
        fit(data = ads_train)

    final_model
}


