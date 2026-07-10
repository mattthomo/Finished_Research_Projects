# this function scores all the ads in terms of good and bad words

get_ad_scores <- function(ad_tokens){

    ad_scores <- ad_tokens %>%
        count(ad_id, type) %>%
        tidyr::pivot_wider(names_from = type, values_from = n, values_fill = 0)

    ad_scores
}
