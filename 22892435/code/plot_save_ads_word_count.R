# this function creates a plot of the frequency of word mentions

plot_save_ads_word_count <- function(ads_tokens, filepath){


    # Masculine-coded words from Gaucher et al.
    masculine_words <- c(
        "active", "adventurous", "aggress", "ambitio", "analytical", "assert",
        "athletic", "autonomous", "battle", "boast", "challeng", "compet", "confident",
        "courage", "decide", "decision", "decisive", "determin", "domina", "dominant",
        "driven", "fearless", "fight", "force", "greedy", "head-strong", "headstrong",
        "hierarch", "hostil", "impulsive", "independen", "individual", "intellect",
        "lead", "logic", "objective", "opinion", "outspoken", "persist", "principle",
        "reckless", "self-confiden", "self-relian", "self-sufficien", "selfconfiden",
        "selfrelian", "selfsufficien", "stubborn", "superior", "unreasonab"
    )

    # Feminine-coded words from Gaucher et al.
    feminine_words <- c(
        "affectionate", "child", "cheer", "collab", "communal", "compassion",
        "connect", "considerate", "cooperat", "depend", "emotiona", "empath",
        "feel", "flatterable", "gentle", "honest", "interdependen", "interpersona",
        "kind", "kinship", "loyal", "modesty", "nag", "nurtur", "pleasant", "polite",
        "quiet", "respon", "sensitiv", "submissive", "support", "sympath",
        "tender", "together", "trust", "understand", "warm", "whin", "yield"
    )

    scores_graph <- ads_tokens %>%
        count(word, sort = T) %>%
        mutate(gender = ifelse(word %in% feminine_words, "feminine", "masculine")) %>%
        slice_head(n = 10)

    g <- scores_graph %>%
        ggplot() +
        geom_col(aes(
            x = reorder(word, n),
            y = n,
            fill = gender
        )) +
        labs(x = "Words",
             y = "Frequency of mentions") +
        ggthemes::scale_fill_few()

    ggsave(filename = filepath, g, width = 10, height = 6)

    g

}
