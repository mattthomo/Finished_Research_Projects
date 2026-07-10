# this function visualises the distribution of sentiment scores

plot_save_sentiment_distribution <- function(gender_sentiments_df, filepath){

    g <- gender_sentiments_df %>%
        ggplot(., aes(sentiment, fill = ad_gender)) +
        geom_density(alpha = 0.5) +
        theme_minimal() +
        theme(legend.position = "bottom") +
        labs(x = "Sentiment scores (scale from -1 to 1)",
             y = "Density",
             fill = "Ad gender")


    ggsave(filename = filepath, g, width = 10, height = 6)

    g
}

