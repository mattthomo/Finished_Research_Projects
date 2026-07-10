# this function houses the code to wrangle the data to be used in a logit model with the top 10 words obtained from the Random Forest prediction

create_logit_data <- function(df){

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

    # same code from `run_rf` function
    word_list <- c(masculine_words, feminine_words)

    df_with_count <- df %>%
        mutate(
            !!!setNames(
                map(word_list, ~ str_count(df$ad_text, regex(.x, ignore_case = TRUE))),
                word_list
            )
        )

    # make sure outcome is binary

    df_logit <- df_with_count %>%
        mutate(
            male_industry = ifelse(job_gender == "male", 1, 0)
        )


   df_logit
}

