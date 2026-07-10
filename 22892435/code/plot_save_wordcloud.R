# this code creates and saves wordcloud

plot_save_wordcloud <- function(tokens_df, filepath){

    library(ggwordcloud)

    g <- tokens_df %>%
         count(word, name = "obs", sort = T) %>%
         # now only want to select certain number of words (i.e. don't want every word)
         sample_frac(weight = obs, size = 0.1) %>%
         ggplot(aes(label = word,
                    size = obs,
                    color = obs)) +
         geom_text_wordcloud() +
         scale_color_gradient(low = "#167bcc",
                              high = "#960018") +
         scale_size_area(max_size = 20) +
         theme_minimal()

    ggsave(filename = filepath, g, width = 8, height = 4)

    g

}
