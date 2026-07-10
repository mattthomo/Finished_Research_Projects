# this function plots the 20 most important variables from the RF model

plot_save_rf_var_importance <- function(model_, filepath){


    masculine_words <- c(
        "active", "adventurous", "aggress", "ambitio", "analytical", "assert",
        "athletic", "autonomous", "battle", "boast", "challeng", "compet", "confident",
        "courage", "decide", "decision", "decisive", "determin", "domina", "dominant",
        "driven", "fearless", "fight", "force", "greedy", "headstrong",
        "hierarch", "hostil", "impulsive", "independen", "individual", "intellect",
        "lead", "logic", "objective", "opinion", "outspoken", "persist", "principle",
        "reckless", "selfconfiden",
        "selfrelian", "selfsufficien", "stubborn", "superior", "unreasonab"
    )

    feminine_words <- c(
        "affectionate", "child", "cheer", "collab", "communal", "compassion",
        "connect", "considerate", "cooperat", "depend", "emotiona", "empath",
        "feel", "flatterable", "gentle", "honest", "interdependen", "interpersona",
        "kind", "kinship", "loyal", "modesty", "nag", "nurtur", "pleasant", "polite",
        "quiet", "respon", "sensitiv", "submissive", "support", "sympath",
        "tender", "together", "trust", "understand", "warm", "whin", "yield"
    )

    importance_df <- as.data.frame(importance(model_)) %>%
        rownames_to_column("word") %>%
        arrange(desc(MeanDecreaseAccuracy)) %>%
        slice_head(n = 20) %>% # top 20
        mutate(gender = case_when(
            word %in% masculine_words ~ "masculine",
            word %in% feminine_words ~ "feminine",
            TRUE ~ "unknown"
        ))

    g <- ggplot(importance_df, aes(x = reorder(word, MeanDecreaseAccuracy),
                              y = MeanDecreaseAccuracy,
                              fill = gender)) +
        geom_col() +
        coord_flip() +
        labs(
            x = "Word",
            y = "Mean decrease in accuracy",
            fill = "Word gender"
        ) +
        ggthemes::scale_fill_few() +
        theme_minimal()

    ggsave(filepath, g, width = 10, height = 6)

    g

}
