# this function codes an ad as either being masculine, feminine or neutral by comparing the nr of gender-coded words in the ad

ads_masc_or_fem <- function(ad_scores_df){

    ads_gender_coded_df <- ad_scores_df %>%
        mutate(ad_gender = case_when(
            feminine > masculine ~ "feminine",
            masculine > feminine ~ "masculine",
            feminine == masculine ~ "neutral"))

    ads_gender_coded_df
}
