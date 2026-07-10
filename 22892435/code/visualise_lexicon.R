# this function visualises the table of the lexicon of gendered words

visualise_lexicon <- function(df, title){

    lexicon <- df %>%
        kable(format = "latex",
              booktabs = TRUE,
              caption = title,
              longtable = T) %>%
        kable_styling(latex_options = c("repeat_header", "striped"),
                      font_size = 8) %>%
        footnote(general = "Source = Gaucher et al. (2011)",
                 threeparttable = T,
                 escape = F)

    lexicon
}