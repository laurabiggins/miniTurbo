library(tidyverse)

raw_data <- read_csv("data/mT_replicate_DIA.csv")

colnames(raw_data) <- stringr::str_remove(
  colnames(raw_data), 
  pattern = fixed("C:\\Rawflles\\Ref1059\\Ref_1059_")
)

colnames(raw_data) <- 
  stringr::str_trim(
    stringr::str_remove(
      colnames(raw_data), 
      pattern = "[0-9]*.raw"
    )
  )
                    
head(raw_data)                    
colnames(raw_data) <- str_replace_all(colnames(raw_data), " ", "_")
colnames(raw_data) <- str_replace_all(colnames(raw_data), "HOM_-", "HOMminus")
colnames(raw_data) <- str_replace_all(colnames(raw_data), fixed("HOM_+"), "HOMplus")
colnames(raw_data) <- str_replace_all(colnames(raw_data), "__", "_")
colnames(raw_data) <- str_replace_all(colnames(raw_data), "__", "_")

wide_data <- raw_data
saveRDS(wide_data, file = "data/wide_data.rds")

long_raw <- raw_data |>
  pivot_longer(
    cols = c(-Genes, -18, -last_col())
  )

tidy <- long_raw |>
  separate(col = name, into = c("s1", "s2", "rep")) |>
  unite(col = full_name, c(s1, s2), remove = FALSE)

#saveRDS(tidy, file = "mT_rep_DIA_tidied.rds")

# change order 
data <- read_rds("data/mT_rep_DIA_tidied.rds")
tidy_ordered <- data |>
  mutate(full_name = factor(full_name, levels = c("mT_HOMminusb","DELTA_HET","mT_HET","mT_HOMplusb")))

#saveRDS(tidy_ordered, file = "data/mT_rep_DIA_tidied.rds")

# summary table for displaying
median_values <- tidy_ordered |>
  select(-s1, -s2) |>
  group_by(full_name, Genes) |>
  summarise(median_val = median(value, na.rm = TRUE)) |>
  ungroup() |>
  pivot_wider(names_from = full_name, values_from = median_val)

# also doing a mean version
mean_values <- tidy_ordered |>
  select(-s1, -s2) |>
  group_by(full_name, Genes) |>
  summarise(mean_val = mean(value, na.rm = TRUE)) |>
  ungroup() |>
  pivot_wider(names_from = full_name, values_from = mean_val)



wide_data <- read_rds("data/wide_data.rds")

wide_summary <- wide_data |>
  select(Genes, `adj_p_val_mT_HET/DELTA_HET`, `logFC_mT_HET/DELTA_HET`) |>
  rename(`adj_pval mT_HET/DELTA_HET` = `adj_p_val_mT_HET/DELTA_HET`) |>
  rename(`logFC mT_HET/DELTA_HET` = `logFC_mT_HET/DELTA_HET`) |>
  left_join(median_values) |>
  rename(Gene = Genes)

saveRDS(wide_summary, file = "data/wide_summary.rds")

wide_mean <- wide_data |>
  select(Genes, `adj_p_val_mT_HET/DELTA_HET`, `logFC_mT_HET/DELTA_HET`) |>
  rename(`adj_pval mT_HET/DELTA_HET` = `adj_p_val_mT_HET/DELTA_HET`) |>
  rename(`logFC mT_HET/DELTA_HET` = `logFC_mT_HET/DELTA_HET`) |>
  left_join(mean_values) |>
  rename(Gene = Genes)

saveRDS(wide_mean, file = "data/wide_mean.rds")

# check this
# mT_HOMminusb Abcb10           NA 


