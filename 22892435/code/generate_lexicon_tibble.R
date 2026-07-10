# this function creates the table of the lexicon of gendered words to be put into the appendix of the Paper

generate_lexicon_tibble <- function(){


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

    # Create tibble with side-by-side columns
    max_length <- max(length(masculine_words), length(feminine_words))

    gendered_words_tibble <- tibble(
        `Masculine-Coded Words` = c(masculine_words, rep(NA, max_length - length(masculine_words))),
        `Feminine-Coded Words` = c(feminine_words, rep("", max_length - length(feminine_words)))
    )

    gendered_words_tibble
}