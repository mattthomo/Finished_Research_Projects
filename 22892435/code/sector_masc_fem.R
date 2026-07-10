# this function splits sectors into masculine- or feminine-dominated sectors

sector_masc_fem <- function(df){


    # my rationale behind splitting between two: some sectors have different gender-dominated roles within broad sector so would lose some information by just coding that sector as single entry. Also will avoid overwriting of gender


    male_esco_jobs <- c("manager", "scientist", "engineer", "web developer", "electrician", "refuse vehicle driver", "analyst", "technician")

    female_esco_jobs <- c("assistant", "nurse", "social worker", "secretary", "clerk", "admin", "counsellor", "child")

    male_sector_jobs <- c("Engineering", "Engineer", "IT", "Finance", "Mining", "Manufacturing", "Construction")

    female_sector_jobs <- c("Hospitality", "Human Resources", "Admin", "Education")

    sector_df <- df %>%
        mutate(job_gender = case_when(
            # male jobs
            grepl((paste(male_esco_jobs, collapse = "|")), esco, ignore.case = T) ~ "male",
            # female jobs
            grepl((paste(female_esco_jobs, collapse = "|")), esco, ignore.case = T) ~ "female",
            # keep rest as unknown, will filter for this later
            TRUE ~ "unknown"))

    sector_df2 <- sector_df %>%
        # only apply to adverts which haven't been coded yet
        filter(job_gender == "unknown") %>%
        mutate(job_gender = case_when(

            # male sector jobs
            grepl((paste(male_sector_jobs, collapse = "|")), sector, ignore.case = T) ~ "male",

            # female sector jobs
            grepl((paste(female_sector_jobs, collapse = "|")), sector, ignore.case = T) ~ "female",

            # keep rest as unknown
    TRUE ~ "unknown"))

    # now join this to df, but first have to create new df of all ads which were already coded

    join_df <- sector_df %>%
        filter(job_gender %in% c("male", "female")) %>%
        bind_rows(sector_df2)

    join_df

}

