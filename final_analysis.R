library(ggradar)
library(tidyverse)
library(readxl)
library(haven)
library(skimr)
library(dplyr)
library(knitr)
library(kableExtra)
library(stringr)
library(tidyr)
library(ggplot2)
library(scales)

# import dataset 
data <- read_csv("~/Desktop/Masterarbeit Studie /1_data/SPQ_21.9.2026.csv")

# Renaming the columns
colnames(data)
data <- data %>%
  rename(Age = `Q2...18`)
data <- data %>%
  rename(
    sex = Q3,
    frequ_combined = Q4,
    frequ_strobe = Q5,
    frequ_psychedelic = Q6)

# deleting empty/ unneccessary columns
data <- data %>%
  select(-Status, -IPAddress, -RecipientLastName, -RecipientFirstName,
         -RecipientEmail, -ExternalReference, -LocationLatitude,
         -LocationLongitude, -DistributionChannel, -UserLanguage)

# new dataset with only complete responses
data_complete <- data %>%
  filter(Finished == "Wahr")

# removing everyone under 18 (most likely only our test runs)
data_complete <- data_complete %>%
  filter(Age >= 18)

# deleting example columns
data_complete <- data_complete %>%
  select(-`Q1_1...23`, -`Q1_2...24`, -`Q1_3...25`)

# renaming the columns more clearly by removing the dots and numbers from 26-52 at the end
data_complete <- data_complete %>%
  rename(
    Q1_1 = `Q1_1...26`,
    Q1_2 = `Q1_2...27`,
    Q1_3 = `Q1_3...28`,
    Q2_1 = `Q2_1...29`,
    Q2_2 = `Q2_2...30`,
    Q2_3 = `Q2_3...31`,
    Q3_1 = `Q3_1...32`,
    Q3_2 = `Q3_2...33`,
    Q3_3 = `Q3_3...34`,
    Q4_1 = `Q4_1...35`,
    Q4_2 = `Q4_2...36`,
    Q4_3 = `Q4_3...37`,
    Q5_1 = `Q5_1...38`,
    Q5_2 = `Q5_2...39`,
    Q5_3 = `Q5_3...40`,
    Q6_1 = `Q6_1...41`,
    Q6_2 = `Q6_2...42`,
    Q6_3 = `Q6_3...43`,
    Q7_1 = `Q7_1...44`,
    Q7_2 = `Q7_2...45`,
    Q7_3 = `Q7_3...46`,
    Q8_1 = `Q8_1...47`,
    Q8_2 = `Q8_2...48`,
    Q8_3 = `Q8_3...49`,
    Q9_1 = `Q9_1...50`,
    Q9_2 = `Q9_2...51`,
    Q9_3 = `Q9_3...52`
  )

# renaming, these aren't the questions 2-9 again, they are questions 29-36
data_complete <- data_complete %>%
  rename(
    Q29_1 = `Q2_1...110`,
    Q29_2 = `Q2_2...111`,
    Q29_3 = `Q2_3...112`,
    Q30_1 = `Q3_1...113`,
    Q30_2 = `Q3_2...114`,
    Q30_3 = `Q3_3...115`,
    Q31_1 = `Q4_1...116`,
    Q31_2 = `Q4_2...117`,
    Q31_3 = `Q4_3...118`,
    Q32_1 = `Q5_1...119`,
    Q32_2 = `Q5_2...120`,
    Q32_3 = `Q5_3...121`,
    Q33_1 = `Q6_1...122`,
    Q33_2 = `Q6_2...123`,
    Q33_3 = `Q6_3...124`,
    Q34_1 = `Q7_1...125`,
    Q34_2 = `Q7_2...126`,
    Q34_3 = `Q7_3...127`,
    Q35_1 = `Q8_1...128`,
    Q35_2 = `Q8_2...129`,
    Q35_3 = `Q8_3...130`,
    Q36_1 = `Q9_1...131`,
    Q36_2 = `Q9_2...132`,
    Q36_3 = `Q9_3...133`
  )

#renaming the additional open response boxes
data_complete <- data_complete %>%
  rename(
    OpenResponse1 = `Q1`,
    OpenResponse2 = `Q2...135`)

# deleting instructional columns for combined & psychedelics
data_complete <- data_complete %>%
  select(-`Q161_1`, -`Q161_2`)

# renaming the questions for everyone who answered for combined AND psychedelics alone to the questionnumber_condition_cp (combined+psychedelic)
data_complete <- data_complete %>%
  rename(
    Q1_1_cp = `Q163_1`,
    Q1_3_cp = `Q163_2`,
    Q2_1_cp = `Q164_1`,
    Q2_3_cp = `Q164_2`,
    Q3_1_cp = `Q165_1`,
    Q3_3_cp = `Q165_2`,
    Q4_1_cp = `Q166_1`,
    Q4_3_cp = `Q166_2`,
    Q5_1_cp = `Q167_1`,
    Q5_3_cp = `Q167_2`,
    Q6_1_cp = `Q168_1`,
    Q6_3_cp = `Q168_2`,
    Q7_1_cp = `Q169_1`,
    Q7_3_cp = `Q169_2`,
    Q8_1_cp = `Q170_1`,
    Q8_3_cp = `Q170_2`,
    Q9_1_cp = `Q171_1`,
    Q9_3_cp = `Q171_2`,
    Q10_1_cp = `Q172_1`,
    Q10_3_cp = `Q172_2`,
    Q11_1_cp = `Q173_1`,
    Q11_3_cp = `Q173_2`,
    Q12_1_cp = `Q174_1`,
    Q12_3_cp = `Q174_2`,
    Q13_1_cp = `Q175_1`,
    Q13_3_cp = `Q175_2`,
    Q14_1_cp = `Q176_1`,
    Q14_3_cp = `Q176_2`,
    Q15_1_cp = `Q177_1`,
    Q15_3_cp = `Q177_2`,
    Q16_1_cp = `Q178_1`,
    Q16_3_cp = `Q178_2`,
    Q17_1_cp = `Q179_1`,
    Q17_3_cp = `Q179_2`,
    Q18_1_cp = `Q180_1`,
    Q18_3_cp = `Q180_2`,
    Q19_1_cp = `Q181_1`,
    Q19_3_cp = `Q181_2`,
    Q20_1_cp = `Q182_1`,
    Q20_3_cp = `Q182_2`,
    Q21_1_cp = `Q183_1`,
    Q21_3_cp = `Q183_2`,
    Q22_1_cp = `Q184_1`,
    Q22_3_cp = `Q184_2`,
    Q23_1_cp = `Q185_1`,
    Q23_3_cp = `Q185_2`,
    Q24_1_cp = `Q186_1`,
    Q24_3_cp = `Q186_2`,
    Q25_1_cp = `Q187_1`,
    Q25_3_cp = `Q187_2`,
    Q26_1_cp = `Q188_1`,
    Q26_3_cp = `Q188_2`,
    Q27_1_cp = `Q189_1`,
    Q27_3_cp = `Q189_2`,
    Q28_1_cp = `Q190_1`,
    Q28_3_cp = `Q190_2`,
    Q29_1_cp = `Q192_1`,
    Q29_3_cp = `Q192_2`,
    Q30_1_cp = `Q193_1`,
    Q30_3_cp = `Q193_2`,
    Q31_1_cp = `Q194_1`,
    Q31_3_cp = `Q194_2`,
    Q32_1_cp = `Q195_1`,
    Q32_3_cp = `Q195_2`,
    Q33_1_cp = `Q196_1`,
    Q33_3_cp = `Q196_2`,
    Q34_1_cp = `Q197_1`,
    Q34_3_cp = `Q197_2`,
    Q35_1_cp = `Q198_1`,
    Q35_3_cp = `Q198_2`,
    Q36_1_cp = `Q199_1`,
    Q36_3_cp = `Q199_2`
  )
data_complete <- data_complete %>%
  rename(
    OpenResponse1_cp = Q200,
    OpenResponse2_cp = Q201
  )


# deleting instructional columns for strobe alone 
data_complete <- data_complete %>%
  select(-`Q202_1`)

# renaming the questions for everyone who answered for strobe alone to the questionnumber_condition_s (strobe alone)
data_complete <- data_complete %>%
  rename(
    Q1_2_s = `Q204_1`,
    Q2_2_s = `Q205_1`,
    Q3_2_s = `Q206_1`,
    Q4_2_s = `Q207_1`,
    Q5_2_s = `Q208_1`,
    Q6_2_s = `Q209_1`,
    Q7_2_s = `Q210_1`,
    Q8_2_s = `Q211_1`,
    Q9_2_s = `Q212_1`,
    Q10_2_s = `Q213_1`,
    Q11_2_s = `Q214_1`,
    Q12_2_s = `Q215_1`,
    Q13_2_s = `Q216_1`,
    Q14_2_s = `Q217_1`,
    Q15_2_s = `Q218_1`,
    Q16_2_s = `Q219_1`,
    Q17_2_s = `Q220_1`,
    Q18_2_s = `Q221_1`,
    Q19_2_s = `Q222_1`,
    Q20_2_s = `Q223_1`,
    Q21_2_s = `Q224_1`,
    Q22_2_s = `Q225_1`,
    Q23_2_s = `Q226_1`,
    Q24_2_s = `Q227_1`,
    Q25_2_s = `Q228_1`,
    Q26_2_s = `Q229_1`,
    Q27_2_s = `Q230_1`,
    Q28_2_s = `Q231_1`,
    Q29_2_s = `Q233_1`,
    Q30_2_s = `Q234_1`,
    Q31_2_s = `Q235_1`,
    Q32_2_s = `Q236_1`,
    Q33_2_s = `Q237_1`,
    Q34_2_s = `Q238_1`,
    Q35_2_s = `Q239_1`,
    Q36_2_s = `Q240_1`
  )

# deleting instructional columns for psychedelic alone 
data_complete <- data_complete %>%
  select(-`Q243_1`)

# renaming the questions for everyone who answered for psychedelic alone to the questionnumber_condition_p (psychedelic alone)
data_complete <- data_complete %>%
  rename(
    Q1_3_p = `Q245_1`,
    Q2_3_p = `Q246_1`,
    Q3_3_p = `Q247_1`,
    Q4_3_p = `Q248_1`,
    Q5_3_p = `Q249_1`,
    Q6_3_p = `Q250_1`,
    Q7_3_p = `Q251_1`,
    Q8_3_p = `Q252_1`,
    Q9_3_p = `Q253_1`,
    Q10_3_p = `Q254_1`,
    Q11_3_p = `Q255_1`,
    Q12_3_p = `Q256_1`,
    Q13_3_p = `Q257_1`,
    Q14_3_p = `Q258_1`,
    Q15_3_p = `Q259_1`,
    Q16_3_p = `Q260_1`,
    Q17_3_p = `Q261_1`,
    Q18_3_p = `Q262_1`,
    Q19_3_p = `Q263_1`,
    Q20_3_p = `Q264_1`,
    Q21_3_p = `Q265_1`,
    Q22_3_p = `Q266_1`,
    Q23_3_p = `Q267_1`,
    Q24_3_p = `Q268_1`,
    Q25_3_p = `Q269_1`,
    Q26_3_p = `Q270_1`,
    Q27_3_p = `Q271_1`,
    Q28_3_p = `Q272_1`,
    Q29_3_p = `Q274_1`,
    Q30_3_p = `Q275_1`,
    Q31_3_p = `Q276_1`,
    Q32_3_p = `Q277_1`,
    Q33_3_p = `Q278_1`,
    Q34_3_p = `Q279_1`,
    Q35_3_p = `Q280_1`,
    Q36_3_p = `Q281_1`
  )

# deleting instructional columns for strobe alone & psychedelic alone 
data_complete <- data_complete %>%
  select(-`Q282_1`, -`Q282_2`)

# renaming the questions for everyone who answered for strobe alone AND psychedelics alone to the questionnumber_condition_sp (strobe+psychedelic)

data_complete <- data_complete %>%
  rename(
    Q1_2_sp = `Q284_1`,
    Q1_3_sp = `Q284_2`,
    Q2_2_sp = `Q285_1`,
    Q2_3_sp = `Q285_2`,
    Q3_2_sp = `Q286_1`,
    Q3_3_sp = `Q286_2`,
    Q4_2_sp = `Q287_1`,
    Q4_3_sp = `Q287_2`,
    Q5_2_sp = `Q288_1`,
    Q5_3_sp = `Q288_2`,
    Q6_2_sp = `Q289_1`,
    Q6_3_sp = `Q289_2`,
    Q7_2_sp = `Q290_1`,
    Q7_3_sp = `Q290_2`,
    Q8_2_sp = `Q291_1`,
    Q8_3_sp = `Q291_2`,
    Q9_2_sp = `Q292_1`,
    Q9_3_sp = `Q292_2`,
    Q10_2_sp = `Q293_1`,
    Q10_3_sp = `Q293_2`,
    Q11_2_sp = `Q294_1`,
    Q11_3_sp = `Q294_2`,
    Q12_2_sp = `Q295_1`,
    Q12_3_sp = `Q295_2`,
    Q13_2_sp = `Q296_1`,
    Q13_3_sp = `Q296_2`,
    Q14_2_sp = `Q297_1`,
    Q14_3_sp = `Q297_2`,
    Q15_2_sp = `Q298_1`,
    Q15_3_sp = `Q298_2`,
    Q16_2_sp = `Q299_1`,
    Q16_3_sp = `Q299_2`,
    Q17_2_sp = `Q300_1`,
    Q17_3_sp = `Q300_2`,
    Q18_2_sp = `Q301_1`,
    Q18_3_sp = `Q301_2`,
    Q19_2_sp = `Q302_1`,
    Q19_3_sp = `Q302_2`,
    Q20_2_sp = `Q303_1`,
    Q20_3_sp = `Q303_2`,
    Q21_2_sp = `Q304_1`,
    Q21_3_sp = `Q304_2`,
    Q22_2_sp = `Q305_1`,
    Q22_3_sp = `Q305_2`,
    Q23_2_sp = `Q306_1`,
    Q23_3_sp = `Q306_2`,
    Q24_2_sp = `Q307_1`,
    Q24_3_sp = `Q307_2`,
    Q25_2_sp = `Q308_1`,
    Q25_3_sp = `Q308_2`,
    Q26_2_sp = `Q309_1`,
    Q26_3_sp = `Q309_2`,
    Q27_2_sp = `Q310_1`,
    Q27_3_sp = `Q310_2`,
    Q28_2_sp = `Q311_1`,
    Q28_3_sp = `Q311_2`,
    Q29_2_sp = `Q313_1`,
    Q29_3_sp = `Q313_2`,
    Q30_2_sp = `Q314_1`,
    Q30_3_sp = `Q314_2`,
    Q31_2_sp = `Q315_1`,
    Q31_3_sp = `Q315_2`,
    Q32_2_sp = `Q316_1`,
    Q32_3_sp = `Q316_2`,
    Q33_2_sp = `Q317_1`,
    Q33_3_sp = `Q317_2`,
    Q34_2_sp = `Q318_1`,
    Q34_3_sp = `Q318_2`,
    Q35_2_sp = `Q319_1`,
    Q35_3_sp = `Q319_2`,
    Q36_2_sp = `Q320_1`,
    Q36_3_sp = `Q320_2`)


# Convert Age to numeric
data_complete$Age <- as.numeric(as.character(data_complete$Age))

# Convert all Q1-36 columns (including _cp, _s, _p, _sp) to numeric
data_complete[, grep("^Q\\d+_\\d+(_(cp|s|p|sp))?$", names(data_complete))] <- lapply(
  data_complete[, grep("^Q\\d+_\\d+(_(cp|s|p|sp))?$", names(data_complete))],
  as.numeric
)


# 1. Neue Spalten erstellen
new_cols <- expand.grid(
  Frage = 1:36,
  Unter = 1:3,
  stringsAsFactors = FALSE
) %>%
  mutate(col_name = paste0("Q", Frage, "_", Unter, "_all")) %>%
  pull(col_name)

data_complete[new_cols] <- NA


# 2. Natürliche Sortierung der _all-Spalten
all_cols <- grep("_all$", names(data_complete), value = TRUE)
ordered_all_cols <- all_cols %>%
  str_extract("\\d+") %>%
  as.numeric() %>%
  order() %>%
  all_cols[.]

other_cols <- setdiff(names(data_complete), all_cols)
data_complete <- data_complete %>%
  select(all_of(other_cols), all_of(ordered_all_cols))

# 3. Zeilen definieren
cp_rows <- c(8, 20)

p_rows <- c(10, 15)
sp_rows <- c(9, 11, 13, 18)
other_rows <- setdiff(1:nrow(data_complete), c(cp_rows, p_rows, sp_rows))

# 4. Werte für die 15 Personen mit vollständigen Werten kopieren
for (i in 1:36) {
  for (j in 1:3) {
    source_col <- paste0("Q", i, "_", j)
    target_col <- paste0("Q", i, "_", j, "_all")
    data_complete[other_rows, target_col] <- data_complete[other_rows, source_col]
  }
}

# 5. Werte für _cp-Personen kopieren (nur existierende Spalten)
for (i in 1:36) {
  for (j in 1:3) {
    target_col <- paste0("Q", i, "_", j, "_all")
    source_col <- paste0("Q", i, "_", j, "_cp")
    if (source_col %in% names(data_complete)) {
      data_complete[cp_rows, target_col] <- data_complete[cp_rows, source_col]
    }
  }
}

# 6. Werte für _p-Personen kopieren (nur Unterfrage 3)
for (i in 1:36) {
  target_col <- paste0("Q", i, "_3_all")
  source_col <- paste0("Q", i, "_3_p")
  if (source_col %in% names(data_complete)) {
    data_complete[p_rows, target_col] <- data_complete[p_rows, source_col]
  }
}

# 7. Werte für _sp-Personen kopieren (nur Unterfrage 2 und 3)
for (i in 1:36) {
  for (j in 2:3) {
    target_col <- paste0("Q", i, "_", j, "_all")
    source_col <- paste0("Q", i, "_", j, "_sp")
    if (source_col %in% names(data_complete)) {
      data_complete[sp_rows, target_col] <- data_complete[sp_rows, source_col]
    }
  }
}

data_complete$frequ_psychedelic[21] <- "once"

# Person 15 aus dem Datensatz entfernen, da zu viele 0 Werte
data_complete <- data_complete %>%
  filter(ResponseId != "R_8NzeFNGP25X1h8R")


#### calculate mean and SD for every individual item

# Select only the columns from Q1_1 to Q36_3
individual_stats <- data_complete %>%
  select(matches("^Q\\d+_\\d+_all$")) %>%   # Selects all columns matching the pattern Q + number + _ + number
  pivot_longer(everything(),            # reshape the data to long format before calculating 
               names_to = "item",
               values_to = "value") %>%
  group_by(item) %>%
  reframe(                                 # reframe instead of summarise to calculate both the mean and SD for each column (returning two rows)
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE))

print(individual_stats, n=108)

# sort the questions 

individual_stats_ordered <- individual_stats %>%
  mutate(question_num = as.numeric(str_extract(item, "(?<=Q)\\d+")),   # Extract main question number (e.g. from "Q10_2" get 10)
         sub_num = as.numeric(str_extract(item, "(?<=_)\\d+"))   # Extract sub-question number (e.g. from "Q10_2" get 2)
  ) %>%
  arrange(question_num, sub_num) %>%
  select(-question_num, -sub_num)                   # Remove helper columns 

print(individual_stats_ordered, n = 108)

### table

kable(individual_stats_ordered,
      caption = "Mean and Standard Deviation for Q1 to Q36",
      format = "html") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                full_width = FALSE)


### plots

# Ensure individual_stats_ordered has the required columns
individual_stats_ordered <- individual_stats_ordered %>%
  mutate(
    question_num = as.numeric(str_extract(item, "(?<=Q)\\d+")),
    sub_num = as.numeric(str_extract(item, "(?<=_)\\d+"))
  )

# Define sections
sections <- list(
  "Altered States of Consciousness" = 1:9,
  "Mystical Experiences" = 10:13,
  "Challenging Experiences" = 14:20,
  "Additional Items for Comparability" = 21:28,
  "Visual Hallucinations" = 29:36
)

# Define custom labels for each question
custom_labels <- c(
  "1" = "Feeling of unity",
  "2" = "Spiritual\nexperience",
  "3" = "Blissful state",
  "4" = "Insightfulness",
  "5" = "Disembodiment",
  "6" = "Impaired\ncontrol/ cognition",
  "7" = "Anxiety",
  "8" = "Audio-visual\nsynesthesia",
  "9" = "Changed meaning\nof percepts",
  "10" = "Insights/\nsacredness",
  "11" = "Positive mood",
  "12" = "Transcendence\nof time & space",
  "13" = "Ineffability",
  "14" = "Fear",
  "15" = "Feelings\nof grief",
  "16" = "Physical\ndistress",
  "17" = "Insanity",
  "18" = "Isolation",
  "19" = "Thoughts/\nfeelings\nof death",
  "20" = "Paranoia",
  "21" = "Easy to let go",
  "22" = "Emotional\nrelease",
  "23" = "Inner\ntension/ stress",
  "24" = "Intense emotions",
  "25" = "Restlessness",
  "26" = "Rich conscious\nexperience",
  "27" = "Expanded spatial\nboundaries",
  "28" = "Connected to\nself/ others",
  "29" = "Geometric\npatterns",
  "30" = "Real world\nthings",
  "31" = "High detail",
  "32" = "Chaotic/\ndisorganised",
  "33" = "Bright",
  "34" = "High contrast",
  "35" = "Focussed on\none point",
  "36" = "Colourful"
)


### jitter plots -----------------------------------------------------
individual_responses <- data_complete %>%
  select(matches("^Q\\d+_\\d+_all$")) %>%  # Select only Qx_y columns
  pivot_longer(everything(),
               names_to = "item",
               values_to = "response") %>%
  mutate(
    question_num = as.numeric(str_extract(item, "(?<=Q)\\d+")),
    sub_num = as.numeric(str_extract(item, "(?<=_)\\d+")),
    question_label = custom_labels[as.character(question_num)]
  )


# Create the combined plot function
plot_section_with_jitter <- function(section_name, question_range) {
  # Filter data for the section
  section_data <- individual_stats_ordered %>%
    filter(question_num %in% question_range) %>%
    mutate(
      question_label = factor(
        custom_labels[as.character(question_num)],
        levels = custom_labels[as.character(question_range)]  # Set the order based on custom_labels
      )
    )
  
  # Filter individual responses for the section
  section_responses <- individual_responses %>%
    filter(question_num %in% question_range) %>%
    mutate(
      question_label = factor(
        custom_labels[as.character(question_num)],
        levels = custom_labels[as.character(question_range)]  # Set the order based on custom_labels
      )
    )
  
  # Create the plot with bars and jitter points
  ggplot() +
    geom_bar(
      data = section_data,
      aes(x = question_label, y = mean, fill = factor(sub_num)),
      stat = "identity",
      width = 0.9,
      color = "black",
      position = position_dodge(width = 0.9)
    ) +
    # Add error bars (inherit fill aesthetic from bars)
    geom_errorbar(
      data = section_data,
      aes(x = question_label, ymin = mean - sd, ymax = mean + sd, fill = factor(sub_num)),
      width = 0.2,
      color = "black",
      position = position_dodge(width = 0.9)
    ) +
    # Add jitter points with black outline and colored fill
    geom_point(
      data = section_responses,
      aes(x = question_label, y = response, fill = factor(sub_num)),  # Remove color, use fill for the dot color
      size = 2,
      alpha = 0.7,
      position = position_dodge(width = 0.9),
      shape = 21,  # Use a shape with fill (e.g., circles)
      color = "black"  # Add black outline
    ) +
    # Scale and labels
    scale_fill_manual(
      values = c("1" = "#CC99FF", "2" = "#FF9999", "3" = "#99CCFF"),
      labels = c("1" = "Combined condition", "2" = "SLS", "3" = "LSD/ psilocybin"),
      name = " "
    ) +
    labs(
      title = section_name,
      x = "Item",
      y = "Value"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(size = 22, angle = 45, hjust = 1, vjust = 1),
      axis.text.y = element_text(size = 16),                  # numbers: 0, 25, 50, ...
      axis.title.y = element_text(size = 18),                 # label: "Value"
      axis.title.x = element_blank(),
      axis.ticks.x = element_blank(),
      strip.text = element_blank(),
      legend.position = "top",
      legend.text = element_text(size = 18),
      plot.margin = margin(t = 5.5, r = 5.5, b = 5.5, l = 40)
    ) +
    facet_grid(. ~ question_label, scales = "free_x", space = "free_x", switch = "x")
}

# Generate plots for each section
plots_with_jitter <- lapply(names(sections), function(section_name) {
  plot_section_with_jitter(section_name, sections[[section_name]])
})

# Display the plots
plots_with_jitter

############################################################################

### spider plots


# Daten für die Fragen 1-9 filtern und Labels zuweisen
spider_data <- individual_stats_ordered %>%
  filter(question_num %in% 1:9) %>%
  mutate(
    question_label = case_when(
      question_num == 1 ~ "Feeling of unity",
      question_num == 2 ~ "Spiritual\nexperience",
      question_num == 3 ~ "Blissful\nstate",
      question_num == 4 ~ "Insightfulness",
      question_num == 5 ~ "Disembodiment",
      question_num == 6 ~ "Impaired control/ cognition",
      question_num == 7 ~ "Anxiety",
      question_num == 8 ~ "Audio-visual\nsynesthesia",
      question_num == 9 ~ "Changed meaning\nof percepts"
    )
  ) %>%
  select(question_num, question_label, sub_num, mean)

# Daten in ein breites Format bringen (für die drei Bedingungen)
spider_data_wide <- spider_data %>%
  pivot_wider(
    names_from = sub_num,
    values_from = mean,
    names_prefix = "Condition_"
  ) %>%
  arrange(question_num)  # Reihenfolge sicherstellen




### Spider Plot for Altered States of Consciousness -------------------------

# Create radar dataframe
radar_data <- spider_data %>%
  select(question_label, sub_num, mean) %>%
  pivot_wider(
    names_from = question_label,
    values_from = mean
  ) %>%
  mutate(
    group = case_when(
      sub_num == 1 ~ "Combined condition",
      sub_num == 2 ~ "SLS",
      sub_num == 3 ~ "LSD/ psilocybin"
    )
  ) %>%
  select(
    group,
    `Feeling of unity`,
    `Spiritual\nexperience`,
    `Blissful\nstate`,
    `Insightfulness`,
    `Disembodiment`,
    `Impaired control/ cognition`,
    Anxiety,
    `Audio-visual\nsynesthesia`,
    `Changed meaning\nof percepts`
  )

# Scale values from 0-100 to 0-1
radar_data_scaled <- radar_data
radar_data_scaled[, -1] <- radar_data_scaled[, -1] / 100

# Double check underlying means
print(radar_data, width = Inf)

# Additional grid circles at 25 and 75
theta <- seq(0, 2 * pi, length.out = 500)

circle25 <- data.frame(
  x = 0.375 * cos(theta),
  y = 0.375 * sin(theta)
)

circle75 <- data.frame(
  x = 0.875 * cos(theta),
  y = 0.875 * sin(theta)
)

# Base spider plot
p <- ggradar(
  radar_data_scaled,
  grid.min = 0,
  grid.mid = 0.5,
  grid.max = 1,
  values.radar = c("0", "50", "100"),
  grid.label.size = 7,
  plot.extent.x.sf = 1.4,        # NEU: mehr Platz links und rechts
  
  group.line.width = 1.5,
  group.point.size = 3,
  
  group.colours = c(
    "#CC99FF",
    "#99CCFF",
    "#FF9999"
  ),
  
  background.circle.colour = "white",
  
  gridline.mid.colour = "grey55",
  gridline.max.colour = "grey55",
  
  axis.label.size = 7,
  legend.position = "top"
) +
  ggtitle("Altered States of Consciousness") +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 18
    ),
    legend.text = element_text(size = 20)
  )

# Final plot with extra dotted circles
p +
  geom_path(
    data = circle25,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  ) +
  geom_path(
    data = circle75,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  )

### Spider Plot for Mystical Experiences ------------------------------------

# Create radar dataframe
radar_data_mystical <- individual_stats_ordered %>%
  filter(question_num %in% 10:13) %>%
  mutate(
    question_label = case_when(
      question_num == 10 ~ "Insights/ sacredness",
      question_num == 11 ~ "Positive\nmood",
      question_num == 12 ~ "Transcendence of time & space",
      question_num == 13 ~ "Ineffability"
    )
  ) %>%
  select(question_label, sub_num, mean) %>%
  pivot_wider(
    names_from = question_label,
    values_from = mean
  ) %>%
  mutate(
    group = case_when(
      sub_num == 1 ~ "Combined Condition",
      sub_num == 2 ~ "SLS",
      sub_num == 3 ~ "LSD/ Psilocybin"
    )
  ) %>%
  select(
    group,
    `Insights/ sacredness`,
    `Positive\nmood`,
    `Transcendence of time & space`,
    `Ineffability`
  )

# Scale values from 0-100 to 0-1
radar_data_mystical_scaled <- radar_data_mystical
radar_data_mystical_scaled[, -1] <-
  radar_data_mystical_scaled[, -1] / 100

# Double check underlying means
print(radar_data_mystical, width = Inf)

# Additional grid circles at 25 and 75
theta <- seq(0, 2 * pi, length.out = 500)

circle25 <- data.frame(
  x = 0.375 * cos(theta),
  y = 0.375 * sin(theta)
)

circle75 <- data.frame(
  x = 0.875 * cos(theta),
  y = 0.875 * sin(theta)
)


# Base spider plot
p <- ggradar(
  radar_data_mystical_scaled,
  grid.min = 0,
  grid.mid = 0.5,
  grid.max = 1,
  values.radar = c("0", "50", "100"),
  grid.label.size = 7,
  
  group.line.width = 1.5,
  group.point.size = 3,
  
  group.colours = c(
    "#CC99FF",
    "#99CCFF",
    "#FF9999"
  ),
  
  background.circle.colour = "white",
  
  gridline.mid.colour = "grey55",
  gridline.max.colour = "grey55",
  
  axis.label.size = 7,
  legend.position = "top"
) +
  ggtitle("Mystical Experiences") +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 18
    ),
    legend.text = element_text(size = 20)
  )

# Final plot with extra dotted circles
p +
  geom_path(
    data = circle25,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  ) +
  geom_path(
    data = circle75,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  )

### Spider Plot for Challenging Experiences -------------------------------

# Create radar dataframe
radar_data_challenging <- individual_stats_ordered %>%
  filter(question_num %in% 14:20) %>%
  mutate(
    question_label = case_when(
      question_num == 14 ~ "Fear",
      question_num == 15 ~ "Feelings\nof grief",
      question_num == 16 ~ "Physical\ndistress",
      question_num == 17 ~ "Insanity",
      question_num == 18 ~ "Isolation",
      question_num == 19 ~ "Thoughts/\nfeelings\nof death",
      question_num == 20 ~ "Paranoia"
    )
  ) %>%
  select(question_label, sub_num, mean) %>%
  pivot_wider(
    names_from = question_label,
    values_from = mean
  ) %>%
  mutate(
    group = case_when(
      sub_num == 1 ~ "Combined Condition",
      sub_num == 2 ~ "SLS",
      sub_num == 3 ~ "LSD/ Psilocybin"
    )
  ) %>%
  select(
    group,
    Fear,
    `Feelings\nof grief`,
    `Physical\ndistress`,
    Insanity,
    Isolation,
    `Thoughts/\nfeelings\nof death`,
    Paranoia
  )

# Scale values from 0-100 to 0-1
radar_data_challenging_scaled <- radar_data_challenging
radar_data_challenging_scaled[, -1] <-
  radar_data_challenging_scaled[, -1] / 100

# Double check underlying means
print(radar_data_challenging, width = Inf)

# Additional grid circles at 25 and 75
theta <- seq(0, 2 * pi, length.out = 500)

circle25 <- data.frame(
  x = 0.375 * cos(theta),
  y = 0.375 * sin(theta)
)

circle75 <- data.frame(
  x = 0.875 * cos(theta),
  y = 0.875 * sin(theta)
)

# Base spider plot
p <- ggradar(
  radar_data_challenging_scaled,
  grid.min = 0,
  grid.mid = 0.5,
  grid.max = 1,
  values.radar = c("0", "50", "100"),
  grid.label.size = 7,
  
  group.line.width = 1.5,
  group.point.size = 3,
  
  group.colours = c(
    "#CC99FF",
    "#99CCFF",
    "#FF9999"
  ),
  
  background.circle.colour = "white",
  
  gridline.mid.colour = "grey55",
  gridline.max.colour = "grey55",
  
  axis.label.size = 7,
  legend.position = "top"
) +
  ggtitle("Challenging Experiences") +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 18
    ),
    legend.text = element_text(size = 20)
  )

# Final plot with extra dotted circles
p +
  geom_path(
    data = circle25,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  ) +
  geom_path(
    data = circle75,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  )


### Spider Plot for Additional Items for Comparability --------------------

# Create radar dataframe
radar_data_comparability <- individual_stats_ordered %>%
  filter(question_num %in% 21:28) %>%
  mutate(
    question_label = case_when(
      question_num == 21 ~ "Easy to let go",
      question_num == 22 ~ "Emotional\nrelease",
      question_num == 23 ~ "Inner\ntension/\nstress",
      question_num == 24 ~ "Intense emotions",
      question_num == 25 ~ "Restlessness",
      question_num == 26 ~ "Rich conscious\nexperience",
      question_num == 27 ~ "Expanded\nspatial\nboundaries",
      question_num == 28 ~ "Connected\nto self/ others"
    )
  ) %>%
  select(question_label, sub_num, mean) %>%
  pivot_wider(
    names_from = question_label,
    values_from = mean
  ) %>%
  mutate(
    group = case_when(
      sub_num == 1 ~ "Combined Condition",
      sub_num == 2 ~ "SLS",
      sub_num == 3 ~ "LSD/ Psilocybin"
    )
  ) %>%
  select(
    group,
    `Easy to let go`,
    `Emotional\nrelease`,
    `Inner\ntension/\nstress`,
    `Intense emotions`,
    Restlessness,
    `Rich conscious\nexperience`,
    `Expanded\nspatial\nboundaries`,
    `Connected\nto self/ others`
  )

# Scale values from 0-100 to 0-1
radar_data_comparability_scaled <- radar_data_comparability
radar_data_comparability_scaled[, -1] <-
  radar_data_comparability_scaled[, -1] / 100

# Double check underlying means
print(radar_data_comparability, width = Inf)

# Additional grid circles at 25 and 75
theta <- seq(0, 2 * pi, length.out = 500)

circle25 <- data.frame(
  x = 0.375 * cos(theta),
  y = 0.375 * sin(theta)
)

circle75 <- data.frame(
  x = 0.875 * cos(theta),
  y = 0.875 * sin(theta)
)

# Base spider plot
p <- ggradar(
  radar_data_comparability_scaled,
  grid.min = 0,
  grid.mid = 0.5,
  grid.max = 1,
  values.radar = c("0", "50", "100"),
  grid.label.size = 7,
  plot.extent.x.sf = 1.4,        # NEU: mehr Platz links und rechts
  
  group.line.width = 1.5,
  group.point.size = 3,
  
  group.colours = c(
    "#CC99FF",
    "#99CCFF",
    "#FF9999"
  ),
  
  background.circle.colour = "white",
  
  gridline.mid.colour = "grey55",
  gridline.max.colour = "grey55",
  
  axis.label.size = 7,
  legend.position = "top"
) +
  ggtitle("Additional Items for Comparability") +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 18
    ),
    legend.text = element_text(size = 20)
  )

# Final plot with extra dotted circles
p +
  geom_path(
    data = circle25,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  ) +
  geom_path(
    data = circle75,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  )

## Spider Plot for Visual Hallucinations ------------------------------------

# Create radar dataframe
radar_data_visual <- individual_stats_ordered %>%
  filter(question_num %in% 29:36) %>%
  mutate(
    question_label = case_when(
      question_num == 29 ~ "Geometric patterns",
      question_num == 30 ~ "Real world things",
      question_num == 31 ~ "High detail",
      question_num == 32 ~ "Chaotic/\ndisorganised",
      question_num == 33 ~ "Bright",
      question_num == 34 ~ "High contrast",
      question_num == 35 ~ "Focussed\non one\npoint",
      question_num == 36 ~ "Colourful"
    )
  ) %>%
  select(question_label, sub_num, mean) %>%
  pivot_wider(
    names_from = question_label,
    values_from = mean
  ) %>%
  mutate(
    group = case_when(
      sub_num == 1 ~ "Combined Condition",
      sub_num == 2 ~ "SLS",
      sub_num == 3 ~ "LSD/ Psilocybin"
    )
  ) %>%
  select(
    group,
    `Geometric patterns`,
    `Real world things`,
    `High detail`,
    `Chaotic/\ndisorganised`,
    Bright,
    `High contrast`,
    `Focussed\non one\npoint`,
    Colourful
  )

# Scale values from 0-100 to 0-1
radar_data_visual_scaled <- radar_data_visual
radar_data_visual_scaled[, -1] <- radar_data_visual_scaled[, -1] / 100

# Double check underlying means
print(radar_data_visual, width = Inf)

# Additional grid circles at 25 and 75
theta <- seq(0, 2 * pi, length.out = 500)

circle25 <- data.frame(
  x = 0.375 * cos(theta),
  y = 0.375 * sin(theta)
)

circle75 <- data.frame(
  x = 0.875 * cos(theta),
  y = 0.875 * sin(theta)
)

# Base spider plot
p <- ggradar(
  radar_data_visual_scaled,
  grid.min = 0,
  grid.mid = 0.5,
  grid.max = 1,
  values.radar = c("0", "50", "100"),
  grid.label.size = 7,
  
  group.line.width = 1.5,
  group.point.size = 3,
  
  group.colours = c(
    "#CC99FF",
    "#99CCFF",
    "#FF9999"
  ),
  
  background.circle.colour = "white",
  
  gridline.mid.colour = "grey55",
  gridline.max.colour = "grey55",
  
  axis.label.size = 7,
  legend.position = "top"
) +
  ggtitle("Visual Hallucinations") +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 18
    ),
    legend.text = element_text(size = 20)
  )

# Final plot with extra dotted circles
p +
  geom_path(
    data = circle25,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  ) +
  geom_path(
    data = circle75,
    aes(x, y),
    inherit.aes = FALSE,
    colour = "grey60",
    linewidth = 0.4,
    linetype = "dotted"
  )




# Mean age
mean_age <- mean(data_complete$Age, na.rm = TRUE)
cat("Mean age:", mean_age, "\n")

# Age range
age_range <- range(data_complete$Age, na.rm = TRUE)
cat("Age range:", age_range[1], "-", age_range[2], "\n")

# Standard deviation for age
sd_age <- sd(data_complete$Age, na.rm = TRUE)
cat("Standard deviation of age:", sd_age, "\n")

#gender
gender_table <- table(data_complete$sex)
gender_table <- as.data.frame(gender_table)

gender_table$Percentage <- round(gender_table$Freq / sum(gender_table$Freq) * 100, 1)

print(gender_table)

#frequencies
# frequ_combined
frequ_combined_table <- table(data_complete$frequ_combined)
frequ_combined_table <- as.data.frame(frequ_combined_table)
frequ_combined_table$Percentage <- round(frequ_combined_table$Freq / sum(frequ_combined_table$Freq) * 100, 2)
cat("frequ_combined:\n")
print(frequ_combined_table)

# frequ_psychedelic
frequ_psychedelic_table <- table(data_complete$frequ_psychedelic)
frequ_psychedelic_table <- as.data.frame(frequ_psychedelic_table)
frequ_psychedelic_table$Percentage <- round(frequ_psychedelic_table$Freq / sum(frequ_psychedelic_table$Freq) * 100, 2)
cat("\nfrequ_psychedelic:\n")
print(frequ_psychedelic_table)

# frequ_strobe
frequ_strobe_table <- table(data_complete$frequ_strobe)
frequ_strobe_table <- as.data.frame(frequ_strobe_table)
frequ_strobe_table$Percentage <- round(frequ_strobe_table$Freq / sum(frequ_strobe_table$Freq) * 100, 2)
cat("\nfrequ_strobe:\n")
print(frequ_strobe_table)



########### t tests #############

# --- 1. Definition der Families und Anzahl der Vergleiche ---


family_mapping_zero <- tibble(
  question_num = c(
    rep(1:9, each = 3),   # ASC: Items 1-9, 3 Conditions (each=3 sorgt für 1,1,1, 2,2,2...)
    rep(10:13, each = 3), # Mystical: Items 10-13, 3 Conditions
    rep(14:20, each = 3), # Challenging: Items 14-20, 3 Conditions
    rep(21:28, each = 3), # Additional: Items 21-28, 3 Conditions
    rep(29:36, each = 3)  # Visual: Items 29-36, 3 Conditions
  ),
  condition_num = c(
    rep(1:3, times = 9),  # Condition 1,2,3 wiederholt für jede Frage
    rep(1:3, times = 4),
    rep(1:3, times = 7),
    rep(1:3, times = 8),
    rep(1:3, times = 8)
  ),
  family = c(
    rep("ASC", 27),
    rep("Mystical", 12),
    rep("Challenging", 21),
    rep("Additional", 24),
    rep("Visual", 24)
  ),
  n_comparisons = c(
    rep(27, 27),
    rep(12, 12),
    rep(21, 21),
    rep(24, 24),
    rep(24, 24)
  )
)

# --- 2. Daten vorbereiten ---
# Nur die relevanten Spalten auswählen
q_cols <- grep("_all$", names(data_complete), value = TRUE)

# Daten in lange Form bringen
long_data <- data_complete %>%
  select(all_of(q_cols)) %>%
  pivot_longer(
    cols = all_of(q_cols),
    names_to = "item_condition",
    values_to = "rating"
  ) %>%
  mutate(
    question_num = as.numeric(str_extract(item_condition, "(?<=Q)\\d+")),
    condition_num = as.numeric(str_extract(item_condition, "(?<=_)\\d+"))
  )

# --- 3. t-Tests gegen Null ---
t_tests_zero <- long_data %>%
  group_by(question_num, condition_num) %>%
  summarise(
    n = sum(!is.na(rating)),
    mean = mean(rating, na.rm = TRUE),
    sd = sd(rating, na.rm = TRUE),
    t_value = t.test(rating, mu = 0)$statistic,
    p_value = t.test(rating, mu = 0)$p.value
  ) %>%
  ungroup()

# --- 4. Family-wise Bonferroni Korrektur (robust) ---
# Wir gruppieren nach Family und wenden p.adjust nur innerhalb der Family an.

t_tests_zero <- t_tests_zero %>%
  left_join(family_mapping_zero, by = c("question_num", "condition_num")) %>%
  group_by(family) %>% # WICHTIG: Gruppierung nach Family
  mutate(
    # p.adjust wendet Bonferroni nun nur auf die p-Werte innerhalb der Family an
    p_corrected = p.adjust(p_value, method = "bonferroni", n = first(n_comparisons)),
    significant = ifelse(p_corrected < 0.05, "yes", "no")
  ) %>%
  ungroup() # Gruppierung aufheben


# --- 5. Saubere Tabelle ---
results_table <- t_tests_zero %>%
  select(question_num, condition_num, n, mean, sd, t_value, p_value, p_corrected, significant) %>%
  mutate(
    significant_label = ifelse(significant == "yes", "✓", "✗"),
    p_display = ifelse(p_corrected < 0.001, "< 0.001",
                       ifelse(p_corrected < 0.01, "< 0.01",
                              ifelse(p_corrected < 0.05, "< 0.05", "n.s.")))
  ) %>%
  arrange(question_num, condition_num)

print(results_table, n = 108)

# --- 6. Plot: Significance pattern across all questions ---
ggplot(t_tests_zero, aes(x = factor(question_num), y = factor(condition_num), fill = significant)) +
  geom_tile(color = "white", size = 0.5) +
  scale_fill_manual(
    values = c("yes" = "#2E8B57", "no" = "#D3D3D3"),
    labels = c("yes" = "Significant", "no" = "Not significant"),
    name = ""
  ) +
  labs(
    title = "Significance Pattern of t-Tests against Zero",
    subtitle = "Bonferroni-corrected (α = 0.05, Family-wise)",
    x = "Question",
    y = "Condition"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray50"),
    panel.grid = element_blank()
  )


####### Paired t-tests #########

# --- 1. Definition der Families und Anzahl der Vergleiche ---
# Jede Frage gehört zu einer Family. Für paired t-tests pro Family:
# ASC: 9 Items × 3 Vergleiche = 27
# Mystical: 4 Items × 3 Vergleiche = 12
# Challenging: 7 Items × 3 Vergleiche = 21
# Additional: 8 Items × 3 Vergleiche = 24
# Visual: 8 Items × 3 Vergleiche = 24

family_mapping_paired <- tibble(
  question_num = c(
    rep(1:9, each = 3),
    rep(10:13, each = 3),
    rep(14:20, each = 3),
    rep(21:28, each = 3),
    rep(29:36, each = 3)
  ),
  comparison = c(
    rep(c("1_vs_2", "1_vs_3", "2_vs_3"), times = 9),
    rep(c("1_vs_2", "1_vs_3", "2_vs_3"), times = 4),
    rep(c("1_vs_2", "1_vs_3", "2_vs_3"), times = 7),
    rep(c("1_vs_2", "1_vs_3", "2_vs_3"), times = 8),
    rep(c("1_vs_2", "1_vs_3", "2_vs_3"), times = 8)
  ),
  family = c(
    rep("ASC", 27),
    rep("Mystical", 12),
    rep("Challenging", 21),
    rep("Additional", 24),
    rep("Visual", 24)
  ),
  n_comparisons = c(
    rep(27, 27),
    rep(12, 12),
    rep(21, 21),
    rep(24, 24),
    rep(24, 24)
  )
)

# --- 2. Alle paired t-Tests in einem Durchlauf berechnen ---
all_tests <- data.frame(
  question_num = integer(),
  comparison = character(),
  n_pairs = integer(),
  mean_1 = numeric(),
  mean_2 = numeric(),
  mean_3 = numeric(),
  t_value = numeric(),
  df = integer(),
  p_raw = numeric(),
  stringsAsFactors = FALSE
)

for(i in 1:36) {
  col_1 <- paste0("Q", i, "_1_all")
  col_2 <- paste0("Q", i, "_2_all")
  col_3 <- paste0("Q", i, "_3_all")
  
  # Vergleich 1 vs 2 (nur Personen mit beiden Conditions)
  d_1_2 <- data_complete[complete.cases(data_complete[[col_1]], data_complete[[col_2]]), ]
  test_1_2 <- t.test(d_1_2[[col_1]], d_1_2[[col_2]], paired = TRUE)
  all_tests <- rbind(all_tests, data.frame(
    question_num = i, comparison = "1_vs_2",
    n_pairs = nrow(d_1_2),
    mean_1 = mean(d_1_2[[col_1]]),
    mean_2 = mean(d_1_2[[col_2]]),
    mean_3 = NA,
    t_value = test_1_2$statistic,
    df = test_1_2$parameter,
    p_raw = test_1_2$p.value,
    stringsAsFactors = FALSE
  ))
  
  # Vergleich 1 vs 3
  d_1_3 <- data_complete[complete.cases(data_complete[[col_1]], data_complete[[col_3]]), ]
  test_1_3 <- t.test(d_1_3[[col_1]], d_1_3[[col_3]], paired = TRUE)
  all_tests <- rbind(all_tests, data.frame(
    question_num = i, comparison = "1_vs_3",
    n_pairs = nrow(d_1_3),
    mean_1 = mean(d_1_3[[col_1]]),
    mean_2 = NA,
    mean_3 = mean(d_1_3[[col_3]]),
    t_value = test_1_3$statistic,
    df = test_1_3$parameter,
    p_raw = test_1_3$p.value,
    stringsAsFactors = FALSE
  ))
  
  # Vergleich 2 vs 3
  d_2_3 <- data_complete[complete.cases(data_complete[[col_2]], data_complete[[col_3]]), ]
  test_2_3 <- t.test(d_2_3[[col_2]], d_2_3[[col_3]], paired = TRUE)
  all_tests <- rbind(all_tests, data.frame(
    question_num = i, comparison = "2_vs_3",
    n_pairs = nrow(d_2_3),
    mean_1 = NA,
    mean_2 = mean(d_2_3[[col_2]]),
    mean_3 = mean(d_2_3[[col_3]]),
    t_value = test_2_3$statistic,
    df = test_2_3$parameter,
    p_raw = test_2_3$p.value,
    stringsAsFactors = FALSE
  ))
}

# --- 3. Family-wise Bonferroni Korrektur ---
all_tests <- all_tests %>%
  left_join(family_mapping_paired, by = c("question_num", "comparison")) %>%
  group_by(family) %>%
  mutate(
    p_corrected = p.adjust(p_raw, method = "bonferroni", n = first(n_comparisons)),
    significant = ifelse(p_corrected < 0.05, "yes", "no")
  ) %>%
  ungroup()

# --- 4. Tabelle nur der signifikanten Ergebnisse ---
significant_results <- all_tests %>%
  filter(significant == "yes") %>%
  mutate(
    Comparison_Label = ifelse(comparison == "1_vs_2", "Combined vs. SLS",
                              ifelse(comparison == "1_vs_3", "Combined vs. LSD/Psy",
                                     "SLS vs. LSD/Psy")),
    p_display = ifelse(p_corrected < 0.001, "< 0.001",
                       ifelse(p_corrected < 0.01, "< 0.01",
                              ifelse(p_corrected < 0.05, "< 0.05", "n.s.")))
  ) %>%
  select(question_num, Comparison_Label, n_pairs, mean_1, mean_2, mean_3, 
         t_value, df, p_raw, p_corrected, p_display) %>%
  arrange(question_num)

print(significant_results, n = 100)

# --- 5. Plot: Heatmap der Signifikanz ---
plot_data <- all_tests %>%
  mutate(
    Comparison_Label = ifelse(comparison == "1_vs_2", "Combined vs. SLS",
                              ifelse(comparison == "1_vs_3", "Combined vs. LSD/Psy",
                                     "SLS vs. LSD/Psy")),
    significance = ifelse(significant == "yes", "Significant", "Not significant")
  )

ggplot(plot_data, aes(x = factor(question_num), y = Comparison_Label, fill = significance)) +
  geom_tile(color = "white", size = 0.5) +
  scale_fill_manual(
    values = c("Significant" = "#2E8B57", "Not significant" = "#D3D3D3"),
    name = "Result"
  ) +
  labs(
    title = "Significance Pattern of Paired t-Tests",
    subtitle = "Bonferroni-corrected (α = 0.05, Family-wise)",
    x = "Question Number",
    y = "Comparison"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray50"),
    panel.grid = element_blank()
  )

print(significant_results, n = Inf, width = Inf)


### drop out rates ####


# removing everyone under 18, who finished (only our test runs)
data <- data %>%
  filter(!(Age < 18 & Finished == "Wahr"))

# Stelle sicher, dass Progress numerisch ist
data$Progress <- as.numeric(data$Progress)

# Stelle sicher, dass Duration numerisch ist (mit Backticks!)
data$`Duration (in seconds)` <- as.numeric(data$`Duration (in seconds)`)

# Finished als Faktor
data$Finished <- factor(data$Finished, levels = c("Falsch", "Wahr"))


data_sorted <- data[order(-data$`Duration (in seconds)`), ]

tabelle <- data_sorted %>%
  select(ResponseId, Progress, `Duration (in seconds)`, Finished) %>%
  mutate(
    Duration_Hours = round(`Duration (in seconds)` / 3600, 2),
    Duration_Minutes = round(`Duration (in seconds)` / 60, 1)
  ) %>%
  select(ResponseId, Progress, Duration_Minutes, Duration_Hours, Finished)

# Einfache, saubere Tabelle 
kable(tabelle, 
      caption = "Bearbeitungszeiten aller Teilnehmer (sortiert nach Dauer)",
      align = "c",
      col.names = c("ID", "Fortschritt (%)", "Dauer (Min.)", "Dauer (Std.)", "Abgeschlossen")) %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                full_width = FALSE,
                position = "left") %>%
  column_spec(1, bold = TRUE)

print(tabelle, n = 60)

# Ersetze "Wahr" durch "True" und "Falsch" durch "False"
tabelle$Finished <- gsub("Wahr", "True", tabelle$Finished)
tabelle$Finished <- gsub("Falsch", "False", tabelle$Finished)

# Zähle die Anzahl pro Gruppe
group_counts <- table(tabelle$Finished)

# Erstelle Label mit Anzahl
legend_labels <- paste0(names(group_counts), " (n=", group_counts, ")")
names(legend_labels) <- names(group_counts)

ggplot(tabelle, aes(x = Duration_Minutes, y = Progress, color = Finished)) +
  geom_point(size = 3, alpha = 0.8) +
  scale_x_continuous(breaks = seq(0, 156, by = 10), limits = c(0, 156)) +
  scale_y_continuous(breaks = seq(0, 100, by = 10), limits = c(0, 100)) +
  scale_color_manual(
    values = c("True" = "#4ECDC4", "False" = "#FF6B6B"),
    labels = legend_labels
  ) +
  labs(
    title = "Progress depending on processing time",
    x = "Processing time (in minutes)",
    y = "Progress (%)",
    color = "Completed"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.text = element_text(size = 10),
    legend.position = "right"
  )


# Für jeden Progress-Level: Zähle wie viele mindestens diesen Level erreicht haben
drop_out <- data %>%
  group_by(Progress) %>%
  summarise(Count = n(), .groups = "drop")

# Konvertiere Progress zu numerisch
drop_out$Progress <- as.numeric(as.character(drop_out$Progress))

# Entferne NA
drop_out <- drop_out[!is.na(drop_out$Progress), ]

# Für jeden Progress-Level: Wie viele haben MINDESTENS diesen Level erreicht?
drop_out <- drop_out[order(drop_out$Progress), ]
drop_out$Cumulative <- sapply(drop_out$Progress, function(x) {
  sum(data$Progress >= x & !is.na(data$Progress))
})

# Erstelle Treppen-Kurve (staircase)
stair_data <- data.frame(Progress = c(), Cumulative = c())

for (i in 1:nrow(drop_out)) {
  curr_progress <- drop_out$Progress[i]
  curr_cumulative <- drop_out$Cumulative[i]
  
  if (i == 1) {
    stair_data <- rbind(stair_data, data.frame(Progress = curr_progress, Cumulative = curr_cumulative))
  } else {
    stair_data <- rbind(stair_data, data.frame(Progress = curr_progress, Cumulative = drop_out$Cumulative[i-1]))
    stair_data <- rbind(stair_data, data.frame(Progress = curr_progress, Cumulative = curr_cumulative))
  }
}

ggplot(stair_data, aes(x = Progress, y = Cumulative)) +
  geom_line(color = "#4ECDC4", size = 1.2) +
  geom_point(data = drop_out, aes(x = Progress, y = Cumulative), color = "#4ECDC4", size = 2) +
  geom_step(color = "#4ECDC4", size = 1.2, aes(group = 1)) +
  scale_y_continuous(breaks = seq(0, 80, by = 20), limits = c(0, 80)) +
  scale_x_continuous(breaks = seq(0, 100, by = 10), limits = c(0, 100)) +
  labs(
    title = "Drop-out Analysis",
    subtitle = "Number of participants who reached at least this progress level",
    x = "Progress (%)",
    y = "Number of Participants"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.text = element_text(size = 16),        # Größere Zahlen an den Achsen
    axis.title = element_text(size = 16, margin = margin(t = 30, r = 0, b = 10, l = 0))         # Größere Achsenbeschriftungen
  )



