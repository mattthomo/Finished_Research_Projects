# this function is specifically used to tokenise the whole `ads` dataframe, due to specific extra commands I run on the dataframe. Don't use for normal tokenisation

get_ads_tokens_masc_fem <- function(careers_df){

    # Masculine-coded words from Gaucher et al.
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

    # Feminine-coded words from Gaucher et al.
    feminine_words <- c(
        "affectionate", "child", "cheer", "collab", "communal", "compassion",
        "connect", "considerate", "cooperat", "depend", "emotiona", "empath",
        "feel", "flatterable", "gentle", "honest", "interdependen", "interpersona",
        "kind", "kinship", "loyal", "modesty", "nag", "nurtur", "pleasant", "polite",
        "quiet", "respon", "sensitiv", "submissive", "support", "sympath",
        "tender", "together", "trust", "understand", "warm", "whin", "yield"
    )

    ads_tokens <- careers_df %>%
        unnest_tokens(word, ad_text) %>%
        mutate(word = tolower(word)) %>%
        mutate(type = case_when(
            word %in% masculine_words ~ "masculine",
            word %in% feminine_words ~ "feminine",
            TRUE ~ NA_character_
        )) %>%
        filter(!is.na(type))

    ads_tokens
}
