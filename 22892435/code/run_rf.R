# this function houses the code to run a random forest on my adverts data

run_rf <- function(df){

    # Create DTM of masculine and feminine words and sector gender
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

    word_list <- c(masculine_words, feminine_words)

    df_with_count <- df %>%
        mutate(
            !!!setNames(
                map(word_list, ~ str_count(df$ad_text, regex(.x, ignore_case = TRUE))),
                word_list
            )
        )

    df_with_count <- df_with_count %>%
        mutate(job_gender = factor(job_gender))

    rf_model <- randomForest(
        formula = as.formula(
            paste("job_gender ~", paste(word_list, collapse = " + "))
        ),
        data = df_with_count,
        importance = TRUE,
        na.action = na.omit
    )
    rf_model

}





