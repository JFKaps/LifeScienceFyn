library(dplyr)
library(stringr)
library(ggplot2)
library(tidyr)
library(scales)

#################
#   Load data   #
#################
setwd("C:/Users/JFKap/OneDrive/Desktop/Life Science Fyn")

data <- read.csv("proff_companies_selenium_20250923_112215.csv")

################
#  Clean data  #
################

# If cell in data is empty/"-", change to NA 
data[data == "-"] <- NA
data[data == ""] <- NA

data$Antal.ansatte[is.na(data$Antal.ansatte)] <- 0

# Rearrange rows in data$Juridisk.navn
data <- data %>%
  arrange(Juridisk.navn)

# Correction of data types
num_cols <- c("Nettoomsætning", "Bruttofortjeneste", "ResultatFørSkat", "ÅretsResultat")
for (col in num_cols) {
  data[, grep(col, colnames(data))] <- 
    lapply(data[, grep(col, colnames(data))], as.numeric)
}

# Correct percentage columns
data <- data %>%
  mutate(across(ends_with(".value"),
                ~ .x %>%
                  str_remove("\\s*%") %>%       # remove " %"
                  str_remove_all("\\.") %>%     # remove thousand separator "."
                  str_replace(",", ".") %>%     # replace decimal comma with "."
                  as.numeric()))

# Remove completely empty columns
data <- data[, colSums(is.na(data)) < nrow(data)]

data <- data %>%
  mutate(
    # Keep only the first 6-digit NACE code
    NACE_code = str_extract(NACE.branche, "^\\d{6}"),
    # Keep the description following the first code
    NACE_desc = str_extract(NACE.branche, "(?<=^\\d{6} ).*?(?=\\d{6}|$)")
  ) %>%
  select(-NACE.branche) %>%
  # Move new columns to before the financial data
  relocate(NACE_code, NACE_desc, .before = "Telefon")

# if in columns 73 to 84 are "Ikke tilfredsst. -" change to "Ikke tilfredsst."
data[,73:84][data[,73:84] == "Ikke tilfredsst. -"] <- "Ikke tilfredsst."

# Save data as CSV
setwd("C:/Users/JFKap/OneDrive/Desktop/Life Science Fyn/myapp/data")
write.csv(data, "companies_cleaned_20250923.csv", row.names = FALSE)

data <- read.csv("companies_cleaned_20250923.csv")

#######################
#  Investigate data   #
#######################

print(data$Branche)

print(length(data))

print(colnames(data[,c(73:84)]))


###################
# Deployment test #
###################
install.packages('rsconnect')
library(rsconnect)

###########################
#   Define firm colors    #
###########################
firm_colors <- data %>%
  distinct(Juridisk.navn) %>%
  arrange(Juridisk.navn) %>%
  mutate(color = hue_pal()(n()))

################################
#   Plot: Nettoomsætning       #
################################
netto_long <- data %>%
  select(Juridisk.navn, starts_with("Nettoomsætning.")) %>%
  pivot_longer(
    cols = starts_with("Nettoomsætning."),
    names_to = "year",
    values_to = "nettoomsætning"
  ) %>%
  mutate(year = str_remove(year, "Nettoomsætning\\."), 
         year = as.integer(year))

ggplot(netto_long, aes(x = year, y = nettoomsætning, 
                       group = Juridisk.navn, color = Juridisk.navn)) +
  geom_line(na.rm = TRUE) +
  geom_point(na.rm = TRUE) +
  scale_color_manual(values = setNames(firm_colors$color, firm_colors$Juridisk.navn)) +
  theme_bw() +
  labs(title = "Nettoomsætning over tid", x = "År", y = "Nettoomsætning")

################################
#   Plot: Bruttofortjeneste     #
################################
brutto_long <- data %>%
  select(Juridisk.navn, starts_with("Bruttofortjeneste.")) %>%
  pivot_longer(
    cols = starts_with("Bruttofortjeneste."),
    names_to = "year",
    values_to = "bruttofortjeneste"
  ) %>%
  mutate(year = str_remove(year, "Bruttofortjeneste\\."), year = as.integer(year))

ggplot(brutto_long, aes(x = year, y = bruttofortjeneste,
                        group = Juridisk.navn, color = Juridisk.navn)) +
  geom_line(na.rm = TRUE) +
  geom_point(na.rm = TRUE) +
  scale_color_manual(values = setNames(firm_colors$color, firm_colors$Juridisk.navn)) +
  theme_bw() +
  labs(title = "Bruttofortjeneste over tid", x = "År", y = "Bruttofortjeneste")

################################
#   Plot: Resultat før skat     #
################################
resultat_long <- data %>%
  select(Juridisk.navn, starts_with("ResultatFørSkat.")) %>%
  pivot_longer(
    cols = starts_with("ResultatFørSkat."),
    names_to = "year",
    values_to = "resultatførskat"
  ) %>%
  mutate(year = str_remove(year, "ResultatFørSkat\\."), year = as.integer(year))

ggplot(resultat_long, aes(x = year, y = resultatførskat,
                          group = Juridisk.navn, color = Juridisk.navn)) +
  geom_line(na.rm = TRUE) +
  geom_point(na.rm = TRUE) +
  scale_color_manual(values = setNames(firm_colors$color, firm_colors$Juridisk.navn)) +
  theme_bw() +
  labs(title = "Resultat før skat over tid", x = "År", y = "Resultat før skat")

################################
#   Plot: Årets resultat        #
################################
aret_long <- data %>%
  select(Juridisk.navn, starts_with("ÅretsResultat.")) %>%
  pivot_longer(
    cols = starts_with("ÅretsResultat."),
    names_to = "year",
    values_to = "åretsresultat"
  ) %>%
  mutate(year = str_remove(year, "ÅretsResultat\\."), year = as.integer(year))

ggplot(aret_long, aes(x = year, y = åretsresultat,
                      group = Juridisk.navn, color = Juridisk.navn)) +
  geom_line(na.rm = TRUE) +
  geom_point(na.rm = TRUE) +
  scale_color_manual(values = setNames(firm_colors$color, firm_colors$Juridisk.navn)) +
  theme_bw() +
  labs(title = "Årets resultat over tid", x = "År", y = "Årets resultat")

###########################
#   Plot: Likviditet      #
###########################
long_liq <- data %>%
  select(Juridisk.navn, `Nuværende.Likviditet (%)`, `Førhenværende.Likviditet (%)`) %>%
  pivot_longer(-Juridisk.navn, names_to = "Tidspunkt", values_to = "Likviditet") %>%
  mutate(Tidspunkt = ifelse(grepl("Nuværende", Tidspunkt), "Nuværende", "Førhenværende"))

ggplot(long_liq, aes(x = reorder(Juridisk.navn, Likviditet), y = Likviditet, fill = Tidspunkt)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_bw() +
  labs(title = "Likviditet – nuværende vs. førhenværende", x = NULL, y = "Likviditet (%)")

###########################
#   Plot: Afkastning      #
###########################
long_afk <- data %>%
  select(Juridisk.navn, `Nuværende.Afkastning (%)`, `Førhenværende.Afkastning (%)`) %>%
  pivot_longer(-Juridisk.navn, names_to = "Tidspunkt", values_to = "Afkastning") %>%
  mutate(Tidspunkt = ifelse(grepl("Nuværende", Tidspunkt), "Nuværende", "Førhenværende"))

ggplot(long_afk, aes(x = reorder(Juridisk.navn, Afkastning), y = Afkastning, fill = Tidspunkt)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_bw() +
  labs(title = "Afkastning – nuværende vs. førhenværende", x = NULL, y = "Afkastning (%)")

###########################
#   Plot: Soliditet       #
###########################
long_sol <- data %>%
  select(Juridisk.navn, `Nuværende.Soliditet (%)`, `Førhenværende.Soliditet (%)`) %>%
  pivot_longer(-Juridisk.navn, names_to = "Tidspunkt", values_to = "Soliditet") %>%
  mutate(Tidspunkt = ifelse(grepl("Nuværende", Tidspunkt), "Nuværende", "Førhenværende"))

ggplot(long_sol, aes(x = reorder(Juridisk.navn, Soliditet), y = Soliditet, fill = Tidspunkt)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_bw() +
  labs(title = "Soliditet – nuværende vs. førhenværende", x = NULL, y = "Soliditet (%)")

###########################
#   Combined boxplots     #
###########################
long_all <- data %>%
  select(Juridisk.navn,
         `Nuværende.Likviditet (%)`, `Førhenværende.Likviditet (%)`,
         `Nuværende.Afkastning (%)`, `Førhenværende.Afkastning (%)`,
         `Nuværende.Soliditet (%)`, `Førhenværende.Soliditet (%)`) %>%
  pivot_longer(-Juridisk.navn,
               names_to = c("Tidspunkt", "Måling"),
               names_pattern = "(Nuværende|Førhenværende)\\.(.*) \\(\\%\\)",
               values_to = "værdi")

ggplot(long_all, aes(x = Tidspunkt, y = værdi, fill = Tidspunkt)) +
  geom_boxplot(outlier.alpha = 0.3) +
  facet_wrap(~ Måling, scales = "free_y") +
  theme_bw() +
  theme(legend.position = "none") +
  labs(title = "Fordeling af centrale nøgletal", y = "Værdi (%)")

# Optional: uncomment if you want to handle outliers better
# + scale_y_log10()
