library(dplyr)
library(ggplot2)
library(tidyr)
library(psych)
library(stringr)
library(effectsize)
library(lme4)
library(lmerTest)
library(modelsummary)
library(emmeans)

## Data
library(readxl)
apo_data <- read_excel("ApoData.xlsx")

############## Distribution of Apologies #############
# Number of unique sender country
n_countries <- combined_data %>%
  summarise(n_sender_countries = n_distinct(Sender))
n_countries

# Apology Scope
apo_data %>%
  count(Recipient) %>%
  mutate(
    percent = round(n / sum(n) * 100, 1)
  )

# Regions
region_distribution <- combined_data %>%
  count(Region) %>%
  mutate(
    percent = round(n / sum(n) * 100, 1)
  ) %>%
  arrange(desc(n))

############### Creating variables #############

### Honor Culture

## Standardize indicators
vars_to_standardize <- c(
  "S_Strength_of_Gun_Laws",
  "S_Civilian_Gun_Ownership",
  "S_Armed_Forces_Personnel",
  "S_Murder_Homicide_Rate",
  "S_Military_Size",
  "S_Military_Spending",
  "S_Homicide"
)
## Check classes
sapply(apo_data[ , vars_to_standardize], class)
## Convert to numeric before standardizing
apo_data[ , vars_to_standardize] <- lapply(apo_data[ , vars_to_standardize],
                                            function(x) as.numeric(as.character(x)))
## Standardize the selected variables and store them in new columns with "_z" suffix
apo_data[ , paste0(vars_to_standardize, "_z")] <- scale(apo_data[ , vars_to_standardize])
# Check reliability
paste0(vars_to_standardize, "_z")
# Get the standardized variable names
z_vars <- paste0(vars_to_standardize, "_z")
# Compute Cronbach's alpha
alpha_result <- psych::alpha(apo_data[ , z_vars], check.keys = TRUE)
# View the results
print(alpha_result) # alpha = .72; drop Armed_Forces-Personnel leads to .75

# Excluding S_Armed_Forces_Personnel
z_vars_no_army <- setdiff(paste0(vars_to_standardize, "_z"),
                          "S_Armed_Forces_Personnel_z")
# Compute a composite score of Honor culture without that item
apo_data$honour_culture_S <- rowMeans(apo_data[ , z_vars_no_army],
                                       na.rm = TRUE)


### Face and Dignity culture

## Reverse-score function (standard Hofstede scales range 0-100)
rev_score <- function(x) { 100 - x }

apo_data$S_IDV_Leg_rev <- rev_score(apo_data$S_IDV_Leg)
apo_data$S_PDI_Leg_rev <- rev_score(apo_data$S_PDI_Leg)
apo_data$S_LTO_Leg_rev <- rev_score(apo_data$S_LTO_Leg)

# Compute Cronbach's alpha for face culture
reliability_face <- apo_data[, c(
  "S_IDV_Leg_rev",
  "S_PDI_Leg",
  "S_UAI_Leg"
)]
alpha_result <- psych::alpha(reliability_face, check.keys = TRUE)

# Composite face culture variables
apo_data$face_culture_S <- rowMeans(apo_data[, c("S_PDI_Leg","S_IDV_Leg_rev","S_UAI_Leg")])

# Compute alpha for dignity culture
reliability_dign <- apo_data[, c(
  "S_IDV_Leg",
  "S_PDI_Leg_rev",
  "S_IND_Leg",
  "S_LTO_Leg_rev"
)]
alpha_result <- psych::alpha(reliability_dign, check.keys = TRUE)

# Composite dignity culture variable
apo_data$dign_culture_S <- rowMeans(apo_data[, c("S_IDV_Leg","S_PDI_Leg_rev",
                                                   "S_IND_Leg","S_LTO_Leg_rev")])

### Human-rated apology intensity

# Human-rated Overall
apo_data[, c("Remorse", "Responsibility", "AdmissionOfInjustice",
              "AcknowledgingHarm", "Forbearance", "Repair")] <-
  lapply(apo_data[, c("Remorse", "Responsibility", "AdmissionOfInjustice",
                       "AcknowledgingHarm", "Forbearance", "Repair")],
         function(x) as.numeric(as.character(x)))

apo_data$Overall <- rowMeans(
  apo_data[, c("Remorse", "Responsibility", "AdmissionOfInjustice",
                "AcknowledgingHarm", "Forbearance", "Repair")],na.rm = TRUE)

### Preparing data subsets
within_data <- apo_data %>%
  filter(str_detect(Group_Rec_1, "^1\\s*=\\s*Within-country$")) %>%
  mutate(country_scope = 0)

between_data <- apo_data %>%
  filter(str_detect(Group_Rec_1, "^2\\s*=\\s*Between-country$")) %>%
  mutate(country_scope = 1)

combined_data <- bind_rows(within_data, between_data)
combined_data <- combined_data %>%
  mutate(
    country_scope_f = factor(
      country_scope,
      levels = c(0, 1),
      labels = c("Within-country", "Between-country")
    )
  )　## We use combined-data in the following main analyses

### Desriptive stats
describe(combined_data$face_culture_S)
describe(combined_data$dign_culture_S)
describe(combined_data$honour_culture_S)
describe(combined_data$comprehensive) # NLP comprehensive
describe(combined_data$overall_word_count) # NLP intensity
describe(combined_data$gelfand_word_count)
describe(combined_data$Overall) # human-rated intensity
combined_data <- combined_data %>%
  mutate(
    Comprehensive2 = as.numeric(as.character(Comprehensive2))
  )
describe(combined_data$Comprehensive2) # human-rated comprehensiveness

### Correlogram by data subsets Figure S1

## Variables
vars_corr <- unique(c(
  "honour_culture_S",
  "face_culture_S",
  "dign_culture_S",
  "gelfand_word_count",
  "overall_word_count",
  "comprehensive",
  "Overall",
  "Comprehensive2"
))

var_labels <- c(
  honour_culture_S = "Honor culture",
  face_culture_S = "Face culture",
  dign_culture_S = "Dignity culture",
  gelfand_word_count = "Gelfand NLP apology intensity",
  overall_word_count = "NLP Apology Intensity",
  comprehensive = "NLP apology comprehensiveness",
  Overall = "Human-rated apology intensity",
  Comprehensive2 = "Human-rated apology comprehensiveness"
)

## Helper functions
to_numeric_cols <- function(df, vars) {
  out <- df[, vars, drop = FALSE]
  out[] <- lapply(out, function(x) {
    if (is.factor(x)) x <- as.character(x)
    suppressWarnings(as.numeric(x))
  })
  out
}

cor_mtest <- function(dat, use = "pairwise.complete.obs", method = "pearson") {
  dat <- as.data.frame(dat)
  n <- ncol(dat)
  p.mat <- matrix(NA_real_, n, n)
  diag(p.mat) <- 0

  for (i in 1:(n - 1)) {
    for (j in (i + 1):n) {
      tmp <- suppressWarnings(cor.test(dat[[i]], dat[[j]], use = use, method = method))
      p.mat[i, j] <- p.mat[j, i] <- tmp$p.value
    }
  }
  colnames(p.mat) <- colnames(dat)
  rownames(p.mat) <- colnames(dat)
  p.mat
}

make_cor_objects <- function(df, vars, use = "pairwise.complete.obs", method = "pearson") {
  missing <- setdiff(vars, names(df))
  if (length(missing) > 0) {
    stop("Missing variables:\n", paste(missing, collapse = ", "))
  }

  dat_corr <- to_numeric_cols(df, vars)

  # drop bad columns
  all_na <- vapply(dat_corr, function(x) all(is.na(x)), logical(1))
  zero_var <- vapply(dat_corr, function(x) length(unique(na.omit(x))) <= 1, logical(1))

  if (any(all_na | zero_var)) {
    dropped <- names(dat_corr)[all_na | zero_var]
    message("Dropping columns: ", paste(dropped, collapse = ", "))
    dat_corr <- dat_corr[, !(all_na | zero_var), drop = FALSE]
  }

  cor_matrix <- cor(dat_corr, use = use, method = method)
  p_matrix <- cor_mtest(dat_corr, use = use, method = method)

  # Apply labels
  new_names <- ifelse(colnames(cor_matrix) %in% names(var_labels),
                      var_labels[colnames(cor_matrix)],
                      colnames(cor_matrix))

  colnames(cor_matrix) <- rownames(cor_matrix) <- new_names
  colnames(p_matrix) <- rownames(p_matrix) <- new_names

  list(cor = cor_matrix, p = p_matrix)
}

# Plot function
plot_corr <- function(cor_matrix, p_matrix, title = NULL) {

  col_pal <- colorRampPalette(c("#BB4444", "#EE9988", "#FFFFFF", "#77AADD", "#4477AA"))(200)

  corrplot::corrplot(
    cor_matrix,
    method = "color",
    col = col_pal,
    type = "full",
    order = "original",
    addCoef.col = "black",
    tl.col = "black",
    tl.srt = 45,
    tl.cex = 0.9,
    number.cex = 0.8,
    diag = TRUE,
    p.mat = p_matrix,
    sig.level = 0.05
  )

  if (!is.null(title)) title(main = title, line = 2)
}

# Run analyses

# between_data
objs_between <- make_cor_objects(between_data, vars_corr)
plot_corr(objs_between$cor, objs_between$p)

# within_data
objs_within <- make_cor_objects(within_data, vars_corr)
plot_corr(objs_within$cor, objs_within$p)


### describe six apology elements intensity (Table S1)
# NLP
describe(combined_data$remorse_word_count)
describe(combined_data$respon_word_count)
describe(combined_data$wrong_word_count)
describe(combined_data$suffer_word_count)
describe(combined_data$forbear_word_count)
describe(combined_data$repair_word_count)
# Human
describe(combined_data$Remorse)
describe(combined_data$Responsibility)
describe(combined_data$AdmissionOfInjustice)
describe(combined_data$AcknowledgingHarm)
describe(combined_data$Forbearance)
describe(combined_data$Repair)
# Correlation between NLP and Human
cor.test(combined_data$remorse_word_count,combined_data$Remorse) # r = .47, p < .001
cor.test(combined_data$respon_word_count,combined_data$Responsibility) # r = .44, p < .001
cor.test(combined_data$wrong_word_count,combined_data$AdmissionOfInjustice) # r = .51, p < .001
cor.test(combined_data$suffer_word_count,combined_data$AcknowledgingHarm) # r = .51, p < .001
cor.test(combined_data$forbear_word_count,combined_data$Forbearance) # r = .41, p < .001
cor.test(combined_data$repair_word_count,combined_data$Repair) # r = .51, p < .001
cor.test(combined_data$overall_word_count,combined_data$Overall) # r = .58, p < .001


### Main analyses preparation
# Center the Total word count
combined_data <- combined_data %>%
  mutate(
    total_word_count_c = total_word_count -
      mean(total_word_count, na.rm = TRUE)
  )

combined_data$face_culture_S <- scale(rowMeans(combined_data[, c("S_PDI_Leg","S_IDV_Leg_rev","S_UAI_Leg")]))
combined_data$dign_culture_S <- scale(rowMeans(combined_data[, c("S_IDV_Leg","S_PDI_Leg_rev",
                                                           "S_IND_Leg","S_LTO_Leg_rev")]))
# Honor-culture indicators retained in the composite
honor_vars <- c(
  "S_Strength_of_Gun_Laws_z",
  "S_Civilian_Gun_Ownership_z",
  "S_Murder_Homicide_Rate_z",
  "S_Military_Size_z",
  "S_Military_Spending_z"
)

# Create and standardize the honor-culture composite
combined_data$honour_culture_S <- scale(
  rowMeans(
    combined_data[, honor_vars],
    na.rm = TRUE
  )
)

##### Apology scope effect coding
combined_data <- combined_data %>%
  mutate(
    country_scope_effect = ifelse(country_scope == 0, -1, 1)
  )

############### Preliminary Results Based on Country-Level Associations  #######################

######### Outcome: Human Rated Apology Intensity ###########
## Residualized outcome
model_y <- lm(
  Overall ~ country_scope_effect + total_word_count_c,
  data = combined_data,
  na.action = na.exclude
)

combined_data <- combined_data %>%
  mutate(
    y_resid1 = resid(model_y, scaled = TRUE)
  )

######### Face culture & human rated apology intensity (Figure 1A)

# 1. Country-level data (ONE row per country + counts)
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    face_culture_S = mean(face_culture_S, na.rm = TRUE),
    y_resid1 = mean(y_resid1, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(face_culture_S))

# 2. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(face_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 5. Plot (residualized relationship)
ggplot(country_data, aes(x = face_culture_S, y = y_resid1)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Face Culture Score",
    y = "Residualized Apology Intensity (Human-rated)"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$face_culture_S,
  country_data$y_resid1,
  use = "complete.obs",
  method = "pearson"
)

######### Honor culture & human rated apology intensity (Figure 1B)

# 1. Country-level data
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    honour_culture_S = mean(honour_culture_S, na.rm = TRUE),
    y_resid1 = mean(y_resid1, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(honour_culture_S))

# 2. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(honour_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 3. Plot (residualized relationship)
ggplot(country_data, aes(x = honour_culture_S, y = y_resid1)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Honor Culture Score",
    y = "Residualized Apology Intensity (Human-rated)"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$honour_culture_S,
  country_data$y_resid1,
  use = "complete.obs",
  method = "pearson"
)

######### Dignity culture & human rated apology intensity (Figure 1C)

# 1. Country-level data
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    dign_culture_S = mean(dign_culture_S, na.rm = TRUE),
    y_resid1 = mean(y_resid1, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(dign_culture_S))

# 2. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(dign_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 3. Plot (residualized relationship)
ggplot(country_data, aes(x = dign_culture_S, y = y_resid1)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Dignity Culture Score",
    y = "Residualized Apology Intensity (Human-rated)"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$dign_culture_S,
  country_data$y_resid1,
  use = "complete.obs",
  method = "pearson"
)


######### Outcome: Human Rated Apology Comprehensiveness ###########

### Residualized Outcome
model_y <- lm(
  Comprehensive2 ~ country_scope_effect + total_word_count_c,
  data = combined_data,
  na.action = na.exclude
)

combined_data <- combined_data %>%
  mutate(
    y_resid2 = resid(model_y, scaled = TRUE)
  )

######### Face culture & human rated apology Comprehensiveness (Figure 2A)

# 1.Country-level data (ONE row per country + counts)
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    face_culture_S = mean(face_culture_S, na.rm = TRUE),
    y_resid2 = mean(y_resid2, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(face_culture_S))

# 4. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(face_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 5. Plot (residualized relationship)
ggplot(country_data, aes(x = face_culture_S, y = y_resid2)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Face Culture Scrore",
    y = "Residualized Apology Comprehensiveness (Human-rated)"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$face_culture_S,
  country_data$y_resid2,
  use = "complete.obs",
  method = "pearson"
)

######### Honor culture & human rated apology comprehensiveness (Figure 2B)

# 1. Country-level data
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    honour_culture_S = mean(honour_culture_S, na.rm = TRUE),
    y_resid2 = mean(y_resid2, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(honour_culture_S))

# 2. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(honour_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 3. Plot (residualized relationship)
ggplot(country_data, aes(x = honour_culture_S, y = y_resid2)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Honor Culture Score",
    y = "Residualized Apology Comprehensiveness (Human-rated)"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$honour_culture_S,
  country_data$y_resid2,
  use = "complete.obs",
  method = "pearson"
)

######### Dignity culture & human rated apology comprehensiveness (Figure 2C)

# 1. Country-level data
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    dign_culture_S = mean(dign_culture_S, na.rm = TRUE),
    y_resid2 = mean(y_resid2, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(dign_culture_S))

# 2. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(dign_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 3. Plot (residualized relationship)
ggplot(country_data, aes(x = dign_culture_S, y = y_resid2)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Dignity Culture Score",
    y = "Residualized Apology Comprehensiveness (Human-rated)"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$dign_culture_S,
  country_data$y_resid2,
  use = "complete.obs",
  method = "pearson"
)


######## Gelfand apology intensity and face culture (Figure S2A)

# 1. Residualize Y (remove controls ONLY)
model_y <- lm(
  gelfand_word_count ~ country_scope_effect + total_word_count_c,
  data = combined_data,
  na.action = na.exclude
)

combined_data <- combined_data %>%
  mutate(
    y_resid3 = resid(model_y, scaled = TRUE)
  )

# 2. Country-level data
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    face_culture_S = mean(face_culture_S, na.rm = TRUE),
    y_resid3 = mean(y_resid3, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(face_culture_S))

# 4. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(face_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 5. Plot (residualized relationship)
ggplot(country_data, aes(x = face_culture_S, y = y_resid3)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Face Culture Score",
    y = "Residualized Gelfand Apology Intensity"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$face_culture_S,
  country_data$y_resid3,
  use = "complete.obs",
  method = "pearson"
)

######## Gelfand apology intensity and honor culture (Figure S2B)

# 1. Same Residualized Y as above
# 2. Country-level data (ONE row per country + counts)
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    honour_culture_S = mean(honour_culture_S, na.rm = TRUE),
    y_resid3 = mean(y_resid3, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(honour_culture_S))

# 3. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(honour_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 5. Plot (residualized relationship)
ggplot(country_data, aes(x = honour_culture_S, y = y_resid3)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Honor Culture Score",
    y = "Residualized Gelfand Apology Intensity"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$honour_culture_S,
  country_data$y_resid3,
  use = "complete.obs",
  method = "pearson"
)


######## Gelfand apology intensity and dignity culture (Figure S2C)

# 1. Same residualized Y as above
# 2. Country-level data (ONE row per country + counts)
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    dign_culture_S = mean(dign_culture_S, na.rm = TRUE),
    y_resid3 = mean(y_resid3, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(dign_culture_S))

# 3. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(dign_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 4. Plot (residualized relationship)
ggplot(country_data, aes(x = dign_culture_S, y = y_resid3)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Dignity Culture Score",
    y = "Residualized Gelfand Apology Intensity"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$dign_culture_S,
  country_data$y_resid3,
  use = "complete.obs",
  method = "pearson"
)


############### Outcome: NLP Comprehensiveness ############
# Residualize Outcome
model_y <- lm(
  comprehensive ~ country_scope_effect + total_word_count_c,
  data = combined_data,
  na.action = na.exclude
)

combined_data <- combined_data %>%
  mutate(
    y_resid4 = resid(model_y, scaled = TRUE)
  )

###### NLP apology Comprehensiveness and face culture (Figure S3A)

# 1. Country-level data
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    face_culture_S = mean(face_culture_S, na.rm = TRUE),
    y_resid4 = mean(y_resid4, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(face_culture_S))

# 2. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(face_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 3. Plot (residualized relationship)
# ================================
ggplot(country_data, aes(x = face_culture_S, y = y_resid4)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Face Culture Score",
    y = "Residualized Apology Comprehensiveness (NLP)"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$face_culture_S,
  country_data$y_resid4,
  use = "complete.obs",
  method = "pearson"
)


######## NLP apology Comprehensiveness and Honor culture (Figure S3B)

# 1. Country-level data
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    honour_culture_S = mean(honour_culture_S, na.rm = TRUE),
    y_resid4 = mean(y_resid4, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(honour_culture_S))

# 2. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(honour_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 3. Plot (residualized relationship)
ggplot(country_data, aes(x = honour_culture_S, y = y_resid4)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Honor Culture Score",
    y = "Residualized Apology Comprehensiveness (NLP)"
  ) +

  theme_minimal()+

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$honour_culture_S,
  country_data$y_resid4,
  use = "complete.obs",
  method = "pearson"
)


######## NLP apology Comprehensiveness and Dignity culture (Figure S3C)

# 1. Country-level data
country_data <- combined_data %>%
  group_by(Sender) %>%
  summarise(
    dign_culture_S = mean(dign_culture_S, na.rm = TRUE),
    y_resid4 = mean(y_resid4, na.rm = TRUE),
    n_apologies = n()
  ) %>%
  filter(!is.na(dign_culture_S))

# 2. Select top 5 & bottom 5 countries
label_data <- country_data %>%
  arrange(dign_culture_S)

label_data <- bind_rows(
  slice(label_data, 1:5),
  slice(label_data, (n()-4):n())
)

# 3. Plot (residualized relationship)
ggplot(country_data, aes(x = dign_culture_S, y = y_resid4)) +

  # bubbles
  geom_point(
    aes(size = n_apologies),
    alpha = 0.6
  ) +

  scale_size_area(
    name = "Number of apologies",
    max_size = 8
  ) +

  # regression line (partial effect)
  geom_smooth(method = "lm", se = TRUE, color = "black") +

  # labels (only extremes)
  geom_text_repel(
    data = label_data,
    aes(label = Sender),
    size = 3.5,
    direction = "y"
  ) +

  labs(
    x = "Country Dignity Culture Score",
    y = "Residualized Apology Comprehensiveness (NLP)"
  ) +

  theme_minimal() +

  theme(
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 13),
    axis.text.y = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

cor.test(
  country_data$dign_culture_S,
  country_data$y_resid4,
  use = "complete.obs",
  method = "pearson"
)


################### Formal Regressions ##########################

############## Outcome: Apology Intensity Human Rated (Table 3)

models <- list(

  # ---------------- Scope ----------------
  "Scope M1 (Effect)" = lmer(
    Overall ~ country_scope_effect + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Face Culture ----------------
  "Face M1" = lmer(
    Overall ~ face_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Face M2 + Scope E" = lmer(
    Overall ~ face_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Face M3 Face x Scope E" = lmer(
    Overall ~ face_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Honor Culture ----------------
  "Honor M1" = lmer(
    Overall ~ honour_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Honor M2 + Scope E" = lmer(
    Overall ~ honour_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Honor M3 Honor x Scope E" = lmer(
    Overall ~ honour_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- dignity Culture ----------------
  "Dignity M1" = lmer(
    Overall ~ dign_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Dignity M2 + Scope E" = lmer(
    Overall ~ dign_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Dignity M3 Dignity x Scope E" = lmer(
    Overall ~ dign_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  )
)

coef_map1 <- c(

  # ----- Scope -----
  "country_scope_effect" =
    "Scope (effect-coded)",

  # ----- Face Culture -----
  "face_culture_S" =
    "Face culture",

  # ----- Honor Culture -----
  "honour_culture_S" =
    "Honor culture",

  # ----- Dignity Culture -----
  "dign_culture_S" =
    "Dignity culture",

  # ----- Interactions -----

  # Face x Scope
  "face_culture_S:country_scope_effect" =
    "Face × Scope (effect)",

  # Honor x Scope
  "honour_culture_S:country_scope_effect" =
    "Honor × Scope (effect)",

  # Dignity x Scope
  "dign_culture_S:country_scope_effect" =
    "Dignity × Scope (effect)",

  # ----- Control -----
  "total_word_count_c" =
    "Total word count (centered)"
)


modelsummary(
  models,
  coef_map = coef_map1,
  statistic = "({std.error})",
  stars = TRUE,
  output = "Table3_Intensity_HumanRated.xlsx"
)

### Simple slopes (Table 4)

# Face
HumanFace_model3 <- lmer(
  Overall ~ face_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(HumanFace_model3)

face_slopes <- emtrends(
  HumanFace_model3,
  specs = ~ country_scope_effect,
  var = "face_culture_S"
)
summary(face_slopes, infer = c(TRUE, TRUE))

face_std <- as.data.frame(
  summary(face_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$Overall, na.rm = TRUE)
# Fully standardized simple slope and SE
face_std <- face_std %>%
  mutate(
    std_slope = face_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
face_std

# Honor
HumanHonor_model3 <- lmer(
  Overall ~ honour_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(HumanHonor_model3)

honor_slopes <- emtrends(
  HumanHonor_model3,
  specs = ~ country_scope_effect,
  var = "honour_culture_S"
)
summary(honor_slopes, infer = c(TRUE, TRUE))

honor_std <- as.data.frame(
  summary(honor_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$Overall, na.rm = TRUE)
# Fully standardized simple slope and SE
honor_std <- honor_std %>%
  mutate(
    std_slope = honour_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
honor_std

# Dignity
HumanDign_model3 <- lmer(
  Overall ~ dign_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(HumanDign_model3)

dignity_slopes <- emtrends(
  HumanDign_model3,
  specs = ~ country_scope_effect,
  var = "dign_culture_S"
)
summary(dignity_slopes, infer = c(TRUE, TRUE))

dignity_std <- as.data.frame(
  summary(dignity_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$Overall, na.rm = TRUE)
# Fully standardized simple slope and SE
dignity_std <- dignity_std %>%
  mutate(
    std_slope = dign_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
dignity_std

## Get standardized coefficients
# new function
get_std_coef_se <- function(model, predictors, outcome, data) {

  # Fixed-effect table
  coef_tab <- summary(model)$coefficients

  # SD of outcome
  sd_y <- sd(data[[outcome]], na.rm = TRUE)

  # Unstandardized Wald CIs
  ci <- confint(
    model,
    parm = predictors,
    method = "Wald"
  )

  # Identify p-value column
  p_col <- grep(
    "Pr\\(",
    colnames(coef_tab),
    value = TRUE
  )

  # Create results
  results <- data.frame(
    Predictor = predictors,

    # Unstandardized
    b = coef_tab[predictors, "Estimate"],
    SE = coef_tab[predictors, "Std. Error"],

    # Standardized
    Beta = coef_tab[predictors, "Estimate"] / sd_y,
    Std_SE = coef_tab[predictors, "Std. Error"] / sd_y,

    # Standardized 95% CI
    Beta_CI_low = ci[predictors, 1] / sd_y,
    Beta_CI_high = ci[predictors, 2] / sd_y,

    # p value
    p = coef_tab[predictors, p_col],

    row.names = NULL
  )

  # Add df if available
  if ("df" %in% colnames(coef_tab)) {
    results$df <- coef_tab[predictors, "df"]
  }

  return(results)
}

get_std_coef_se(
  models[["Scope M1 (Effect)"]],
  predictor = c("country_scope_effect",
                "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)

get_std_coef_se(
  models[["Face M1"]],
  predictors = c(
    "face_culture_S",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)
get_std_coef_se(
  models[["Face M2 + Scope E"]],
  predictors = c(
    "face_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)
get_std_coef_se(
  models[["Face M3 Face x Scope E"]],
  predictors = c(
    "face_culture_S",
    "country_scope_effect",
    "face_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)

get_std_coef_se(
  models[["Honor M1"]],
  predictors = c(
    "honour_culture_S",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)
get_std_coef_se(
  models[["Honor M2 + Scope E"]],
  predictors = c(
    "honour_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)
get_std_coef_se(
  models[["Honor M3 Honor x Scope E"]],
  predictors = c(
    "honour_culture_S",
    "country_scope_effect",
    "honour_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)

get_std_coef_se(
  models[["Dignity M1"]],
  predictors = c(
    "dign_culture_S",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)
get_std_coef_se(
  models[["Dignity M2 + Scope E"]],
  predictors = c(
    "dign_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)
get_std_coef_se(
  models[["Dignity M3 Dignity x Scope E"]],
  predictors = c(
    "dign_culture_S",
    "country_scope_effect",
    "dign_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Overall",
  data = combined_data
)

####################### Outcome: Comprehensive Human Rated (Table 5)

models <- list(

  # ---------------- Scope ----------------
  "Scope M1 (Effect)" = lmer(
    Comprehensive2 ~ country_scope_effect + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Face Culture ----------------
  "Face M1" = lmer(
    Comprehensive2 ~ face_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Face M2 + Scope E" = lmer(
    Comprehensive2 ~ face_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Face M3 Face x Scope E" = lmer(
    Comprehensive2 ~ face_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Honor Culture ----------------
  "Honor M1" = lmer(
    Comprehensive2 ~ honour_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Honor M2 + Scope E" = lmer(
    Comprehensive2 ~ honour_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Honor M3 Honor x Scope E" = lmer(
    Comprehensive2 ~ honour_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- dignity Culture ----------------
  "Dignity M1" = lmer(
    Comprehensive2 ~ dign_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Dignity M2 + Scope E" = lmer(
    Comprehensive2 ~ dign_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Dignity M3 Dignity x Scope E" = lmer(
    Comprehensive2 ~ dign_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  )
)

coef_map2 <- c(

  # ----- Scope -----
  "country_scope_effect" =
    "Scope (effect-coded)",

  # ----- Face Culture -----
  "face_culture_S" =
    "Face culture",

  # ----- Honor Culture -----
  "honour_culture_S" =
    "Honor culture",

  # ----- Dignity Culture -----
  "dign_culture_S" =
    "Dignity culture",

  # ----- Interactions -----

  # Face x Scope
  "face_culture_S:country_scope_effect" =
    "Face × Scope (effect)",

  # Honor x Scope
  "honour_culture_S:country_scope_effect" =
    "Honor × Scope (effect)",

  # Dignity x Scope
  "dign_culture_S:country_scope_effect" =
    "Dignity × Scope (effect)",

  # ----- Control -----
  "total_word_count_c" =
    "Total word count (centered)"
)

modelsummary(
  models,
  coef_map = coef_map2,
  statistic = "({std.error})",
  stars = TRUE,
  output = "Table5_Comprehensiveness_HumanRated.xlsx"
)

### Simple slopes (Table 6)

# Face
HumanFaceCompre_model3 <- lmer(
  Comprehensive2 ~ face_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(HumanFaceCompre_model3)

face_slopes <- emtrends(
  HumanFaceCompre_model3,
  specs = ~ country_scope_effect,
  var = "face_culture_S"
)
summary(face_slopes, infer = c(TRUE, TRUE))

face_std <- as.data.frame(
  summary(face_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$Comprehensive2, na.rm = TRUE)
# Fully standardized simple slope and SE
face_std <- face_std %>%
  mutate(
    std_slope = face_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
face_std

# Honor
HumanHonorCompre_model3 <- lmer(
  Comprehensive2 ~ honour_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(HumanHonorCompre_model3)

honor_slopes <- emtrends(
  HumanHonorCompre_model3,
  specs = ~ country_scope_effect,
  var = "honour_culture_S"
)
summary(honor_slopes, infer = c(TRUE, TRUE))

honor_std <- as.data.frame(
  summary(honor_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$Comprehensive2, na.rm = TRUE)
# Fully standardized simple slope and SE
honor_std <- honor_std %>%
  mutate(
    std_slope = honour_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
honor_std

# Dignity
HumanDignCompre_model3 <- lmer(
  Comprehensive2 ~ dign_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(HumanDignCompre_model3)

dignity_slopes <- emtrends(
  HumanDignCompre_model3,
  specs = ~ country_scope_effect,
  var = "dign_culture_S"
)
summary(dignity_slopes, infer = c(TRUE, TRUE))

dignity_std <- as.data.frame(
  summary(dignity_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$Comprehensive2, na.rm = TRUE)
# Fully standardized simple slope and SE
dignity_std <- dignity_std %>%
  mutate(
    std_slope = dign_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
dignity_std

## Get standardized coefficients

get_std_coef_se(
  models[["Scope M1 (Effect)"]],
  predictor = c("country_scope_effect",
                "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)

get_std_coef_se(
  models[["Face M1"]],
  predictors = c(
    "face_culture_S",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)
get_std_coef_se(
  models[["Face M2 + Scope E"]],
  predictors = c(
    "face_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)
get_std_coef_se(
  models[["Face M3 Face x Scope E"]],
  predictors = c(
    "face_culture_S",
    "country_scope_effect",
    "face_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)

get_std_coef_se(
  models[["Honor M1"]],
  predictors = c(
    "honour_culture_S",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)
get_std_coef_se(
  models[["Honor M2 + Scope E"]],
  predictors = c(
    "honour_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)
get_std_coef_se(
  models[["Honor M3 Honor x Scope E"]],
  predictors = c(
    "honour_culture_S",
    "country_scope_effect",
    "honour_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)

get_std_coef_se(
  models[["Dignity M1"]],
  predictors = c(
    "dign_culture_S",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)
get_std_coef_se(
  models[["Dignity M2 + Scope E"]],
  predictors = c(
    "dign_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)
get_std_coef_se(
  models[["Dignity M3 Dignity x Scope E"]],
  predictors = c(
    "dign_culture_S",
    "country_scope_effect",
    "dign_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "Comprehensive2",
  data = combined_data
)

####### Outcome: Apology Intensity Gelfand (Table 7)

models <- list(

  # ---------------- Scope ----------------
  "Scope M1 (Effect)" = lmer(
    gelfand_word_count ~ country_scope_effect + offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Face Culture ----------------
  "Face M1" = lmer(
    gelfand_word_count ~ face_culture_S + offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Face M2 + Scope E" = lmer(
    gelfand_word_count ~ face_culture_S + country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Face M3 Face x Scope E" = lmer(
    gelfand_word_count ~ face_culture_S * country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Honor Culture ----------------
  "Honor M1" = lmer(
    gelfand_word_count ~ honour_culture_S + offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Honor M2 + Scope E" = lmer(
    gelfand_word_count ~ honour_culture_S + country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Honor M3 Honor x Scope E" = lmer(
    gelfand_word_count ~ honour_culture_S * country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  # ---------------- dignity Culture ----------------
  "Dignity M1" = lmer(
    gelfand_word_count ~ dign_culture_S + offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Dignity M2 + Scope E" = lmer(
    gelfand_word_count ~ dign_culture_S + country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Dignity M3 Dignity x Scope E" = lmer(
    gelfand_word_count ~ dign_culture_S * country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  )
)

coef_map3 <- c(

  # ----- Scope -----
  "country_scope_effect" =
    "Scope (effect-coded)",

  # ----- Face Culture -----
  "face_culture_S" =
    "Face culture",

  # ----- Honor Culture -----
  "honour_culture_S" =
    "Honor culture",

  # ----- Dignity Culture -----
  "dign_culture_S" =
    "Dignity culture",

  # ----- Interactions -----
  # Face x Scope
  "face_culture_S:country_scope_effect" =
    "Face × Scope (effect)",

  # Honor x Scope
  "honour_culture_S:country_scope_effect" =
    "Honor × Scope (effect)",

  # Dignity x Scope
  "dign_culture_S:country_scope_effect" =
    "Dignity × Scope (effect)",

  # ----- Control -----
  "total_word_count_c" =
    "Total word count (centered)"
)

modelsummary(
  models,
  coef_map = coef_map3,
  statistic = "({std.error})",
  stars = TRUE,
  output = "Table7_Intensity_Gelfand.xlsx"
)

################## Simple slopes (Table 8)

# Face
GelfandFace_model3 <- lmer(
  gelfand_word_count ~ face_culture_S * country_scope_effect +
    offset(log(total_word_count)) + (1 | Sender),
  data = combined_data
)
summary(GelfandFace_model3)

face_slopes <- emtrends(
  GelfandFace_model3,
  specs = ~ country_scope_effect,
  var = "face_culture_S"
)
summary(face_slopes, infer = c(TRUE, TRUE))

face_std <- as.data.frame(
  summary(face_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$gelfand_word_count, na.rm = TRUE)
# Fully standardized simple slope and SE
face_std <- face_std %>%
  mutate(
    std_slope = face_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
face_std

# Honor
GelfandHonor_model3 <- lmer(
  gelfand_word_count ~ honour_culture_S * country_scope_effect +
    offset(log(total_word_count)) + (1 | Sender),
  data = combined_data
)
summary(GelfandHonor_model3)

honor_slopes <- emtrends(
  GelfandHonor_model3,
  specs = ~ country_scope_effect,
  var = "honour_culture_S"
)
summary(honor_slopes, infer = c(TRUE, TRUE))

honor_std <- as.data.frame(
  summary(honor_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$gelfand_word_count, na.rm = TRUE)
# Fully standardized simple slope and SE
honor_std <- honor_std %>%
  mutate(
    std_slope = honour_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
honor_std

# Dignity
GelfandDign_model3 <- lmer(
  gelfand_word_count ~ dign_culture_S * country_scope_effect +
    offset(log(total_word_count)) + (1 | Sender),
  data = combined_data
)
summary(GelfandDign_model3)

dignity_slopes <- emtrends(
  GelfandDign_model3,
  specs = ~ country_scope_effect,
  var = "dign_culture_S"
)
summary(dignity_slopes, infer = c(TRUE, TRUE))

dignity_std <- as.data.frame(
  summary(dignity_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$gelfand_word_count, na.rm = TRUE)
# Fully standardized simple slope and SE
dignity_std <- dignity_std %>%
  mutate(
    std_slope = dign_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
dignity_std


############### Outcome: Comprehensive NLP (Table 9)

models <- list(

  # ---------------- Scope ----------------
  "Scope M1 (Effect)" = lmer(
    comprehensive ~ country_scope_effect + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Face Culture ----------------
  "Face M1" = lmer(
    comprehensive ~ face_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Face M2 + Scope E" = lmer(
    comprehensive ~ face_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Face M3 Face x Scope E" = lmer(
    comprehensive ~ face_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Honor Culture ----------------
  "Honor M1" = lmer(
    comprehensive ~ honour_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Honor M2 + Scope E" = lmer(
    comprehensive ~ honour_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Honor M3 Honor x Scope E" = lmer(
    comprehensive ~ honour_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  # ---------------- dignity Culture ----------------
  "Dignity M1" = lmer(
    comprehensive ~ dign_culture_S + total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Dignity M2 + Scope E" = lmer(
    comprehensive ~ dign_culture_S + country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  ),

  "Dignity M3 Dignity x Scope E" = lmer(
    comprehensive ~ dign_culture_S * country_scope_effect +
      total_word_count_c + (1 | Sender),
    data = combined_data
  )
)

coef_map4 <- c(

  # ----- Scope -----
  "country_scope_effect" =
    "Scope (effect-coded)",

  # ----- Face Culture -----
  "face_culture_S" =
    "Face culture",

  # ----- Honor Culture -----
  "honour_culture_S" =
    "Honor culture",

  # ----- Dignity Culture -----
  "dign_culture_S" =
    "Dignity culture",

  # ----- Interactions -----

  # Face x Scope
  "face_culture_S:country_scope_effect" =
    "Face × Scope (effect)",

  # Honor x Scope
  "honour_culture_S:country_scope_effect" =
    "Honor × Scope (effect)",

  # Dignity x Scope
  "dign_culture_S:country_scope_effect" =
    "Dignity × Scope (effect)",

  # ----- Control -----
  "total_word_count_c" =
    "Total word count (centered)"
)

modelsummary(
  models,
  coef_map = coef_map4,
  statistic = "({std.error})",
  stars = TRUE,
  output = "Table9_Comprehensiveness_NLP.xlsx"
)

### Simple slopes (Table 10)

# Face
nlpFaceCompre_model3 <- lmer(
  comprehensive ~ face_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(nlpFaceCompre_model3)

face_slopes <- emtrends(
  nlpFaceCompre_model3,
  specs = ~ country_scope_effect,
  var = "face_culture_S"
)
summary(face_slopes, infer = c(TRUE, TRUE))

face_std <- as.data.frame(
  summary(face_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$comprehensive, na.rm = TRUE)
# Fully standardized simple slope and SE
face_std <- face_std %>%
  mutate(
    std_slope = face_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
face_std

# Honor
nlpHonorCompre_model3 <- lmer(
  comprehensive ~ honour_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(nlpHonorCompre_model3)

honor_slopes <- emtrends(
  nlpHonorCompre_model3,
  specs = ~ country_scope_effect,
  var = "honour_culture_S"
)
summary(honor_slopes, infer = c(TRUE, TRUE))

honor_std <- as.data.frame(
  summary(honor_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$comprehensive, na.rm = TRUE)
# Fully standardized simple slope and SE
honor_std <- honor_std %>%
  mutate(
    std_slope = honour_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
honor_std

# Dignity
nlpDignCompre_model3 <- lmer(
  comprehensive ~ dign_culture_S * country_scope_effect +
    total_word_count_c + (1 | Sender),
  data = combined_data
)
summary(nlpDignCompre_model3)

dignity_slopes <- emtrends(
  nlpDignCompre_model3,
  specs = ~ country_scope_effect,
  var = "dign_culture_S"
)
summary(dignity_slopes, infer = c(TRUE, TRUE))

dignity_std <- as.data.frame(
  summary(dignity_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$comprehensive, na.rm = TRUE)
# Fully standardized simple slope and SE
dignity_std <- dignity_std %>%
  mutate(
    std_slope = dign_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
dignity_std

## Get standardized coefficients

get_std_coef_se(
  models[["Scope M1 (Effect)"]],
  predictor = c("country_scope_effect",
                "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)

get_std_coef_se(
  models[["Face M1"]],
  predictors = c(
    "face_culture_S",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)
get_std_coef_se(
  models[["Face M2 + Scope E"]],
  predictors = c(
    "face_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)
get_std_coef_se(
  models[["Face M3 Face x Scope E"]],
  predictors = c(
    "face_culture_S",
    "country_scope_effect",
    "face_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)

get_std_coef_se(
  models[["Honor M1"]],
  predictors = c(
    "honour_culture_S",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)
get_std_coef_se(
  models[["Honor M2 + Scope E"]],
  predictors = c(
    "honour_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)
get_std_coef_se(
  models[["Honor M3 Honor x Scope E"]],
  predictors = c(
    "honour_culture_S",
    "country_scope_effect",
    "honour_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)

get_std_coef_se(
  models[["Dignity M1"]],
  predictors = c(
    "dign_culture_S",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)
get_std_coef_se(
  models[["Dignity M2 + Scope E"]],
  predictors = c(
    "dign_culture_S",
    "country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)
get_std_coef_se(
  models[["Dignity M3 Dignity x Scope E"]],
  predictors = c(
    "dign_culture_S",
    "country_scope_effect",
    "dign_culture_S:country_scope_effect",
    "total_word_count_c"
  ),
  outcome = "comprehensive",
  data = combined_data
)

################### Outcome: Apology Intensity NLP (Table S2)

models <- list(

  # ---------------- Scope ----------------
  "Scope M1 (Effect)" = lmer(
    overall_word_count ~ country_scope_effect + offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Face Culture ----------------
  "Face M1" = lmer(
    overall_word_count ~ face_culture_S + offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Face M2 + Scope E" = lmer(
    overall_word_count ~ face_culture_S + country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Face M3 Face x Scope E" = lmer(
    overall_word_count ~ face_culture_S * country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  # ---------------- Honor Culture ----------------
  "Honor M1" = lmer(
    overall_word_count ~ honour_culture_S + offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Honor M2 + Scope E" = lmer(
    overall_word_count ~ honour_culture_S + country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Honor M3 Honor x Scope E" = lmer(
    overall_word_count ~ honour_culture_S * country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  # ---------------- dignity Culture ----------------
  "Dignity M1" = lmer(
    overall_word_count ~ dign_culture_S + offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Dignity M2 + Scope E" = lmer(
    overall_word_count ~ dign_culture_S + country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  ),

  "Dignity M3 Dignity x Scope E" = lmer(
    overall_word_count ~ dign_culture_S * country_scope_effect +
      offset(log(total_word_count)) + (1 | Sender),
    data = combined_data
  )
)

coef_map5 <- c(

  # ----- Scope -----
  "country_scope_effect" =
    "Scope (effect-coded)",

  # ----- Face Culture -----
  "face_culture_S" =
    "Face culture",

  # ----- Honor Culture -----
  "honour_culture_S" =
    "Honor culture",

  # ----- Dignity Culture -----
  "dign_culture_S" =
    "Dignity culture",

  # ----- Interactions -----

  # Face x Scope
  "face_culture_S:country_scope_effect" =
    "Face × Scope (effect)",

  # Honor x Scope
  "honour_culture_S:country_scope_effect" =
    "Honor × Scope (effect)",

  # Dignity x Scope
  "dign_culture_S:country_scope_effect" =
    "Dignity × Scope (effect)",

  # ----- Control -----
  "total_word_count_c" =
    "Total word count (centered)"
)

modelsummary(
  models,
  coef_map = coef_map5,
  statistic = "({std.error})",
  stars = TRUE,
  output = "TableS2_Intensity_NLP.xlsx"
)

### Simple slope (Table S3)
#Face
nlpFace_model3 <- lmer(
  overall_word_count ~ face_culture_S * country_scope_effect +
    offset(log(total_word_count)) + (1 | Sender),
  data = combined_data
)
summary(nlpFace_model3)

face_slopes <- emtrends(
  nlpFace_model3,
  specs = ~ country_scope_effect,
  var = "face_culture_S"
)
summary(face_slopes, infer = c(TRUE, TRUE))

face_std <- as.data.frame(
  summary(face_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$overall_word_count, na.rm = TRUE)
# Fully standardized simple slope and SE
face_std <- face_std %>%
  mutate(
    std_slope = face_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
face_std

# Honor
nlpHonor_model3 <- lmer(
  overall_word_count ~ honour_culture_S * country_scope_effect +
    offset(log(total_word_count)) + (1 | Sender),
  data = combined_data
)
summary(nlpHonor_model3)

honor_slopes <- emtrends(
  nlpHonor_model3,
  specs = ~ country_scope_effect,
  var = "honour_culture_S"
)
summary(honor_slopes, infer = c(TRUE, TRUE))

honor_std <- as.data.frame(
  summary(honor_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$overall_word_count, na.rm = TRUE)
# Fully standardized simple slope and SE
honor_std <- honor_std %>%
  mutate(
    std_slope = honour_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
honor_std

# Dignity
nlpDign_model3 <- lmer(
  overall_word_count ~ dign_culture_S * country_scope_effect +
    offset(log(total_word_count)) + (1 | Sender),
  data = combined_data
)
summary(nlpDign_model3)

dignity_slopes <- emtrends(
  nlpDign_model3,
  specs = ~ country_scope_effect,
  var = "dign_culture_S"
)
summary(dignity_slopes, infer = c(TRUE, TRUE))

dignity_std <- as.data.frame(
  summary(dignity_slopes, infer = c(TRUE, TRUE))
)
# SD of the DV in the analytic sample
sd_y <- sd(combined_data$overall_word_count, na.rm = TRUE)
# Fully standardized simple slope and SE
dignity_std <- dignity_std %>%
  mutate(
    std_slope = dign_culture_S.trend / sd_y,
    std_SE = SE / sd_y,
    std_lower_CI = lower.CL / sd_y,
    std_upper_CI = upper.CL / sd_y
  )
dignity_std


## Get standardized coefficients

get_std_coef_se(
  models[["Scope M1 (Effect)"]],
  predictor = "country_scope_effect",
  outcome = "overall_word_count",
  data = combined_data
)

get_std_coef_se(
  models[["Face M1"]],
  predictor = "face_culture_S",
  outcome = "overall_word_count",
  data = combined_data
)
get_std_coef_se(
  models[["Face M2 + Scope E"]],
  predictors = c(
    "face_culture_S",
    "country_scope_effect"
  ),
  outcome = "overall_word_count",
  data = combined_data
)
get_std_coef_se(
  models[["Face M3 Face x Scope E"]],
  predictors = c(
    "face_culture_S",
    "country_scope_effect",
    "face_culture_S:country_scope_effect"
  ),
  outcome = "overall_word_count",
  data = combined_data
)

get_std_coef_se(
  models[["Honor M1"]],
  predictor = "honour_culture_S",
  outcome = "overall_word_count",
  data = combined_data
)
get_std_coef_se(
  models[["Honor M2 + Scope E"]],
  predictors = c(
    "honour_culture_S",
    "country_scope_effect"
  ),
  outcome = "overall_word_count",
  data = combined_data
)
get_std_coef_se(
  models[["Honor M3 Honor x Scope E"]],
  predictors = c(
    "honour_culture_S",
    "country_scope_effect",
    "honour_culture_S:country_scope_effect"
  ),
  outcome = "overall_word_count",
  data = combined_data
)

get_std_coef_se(
  models[["Dignity M1"]],
  predictor = "dign_culture_S",
  outcome = "overall_word_count",
  data = combined_data
)
get_std_coef_se(
  models[["Dignity M2 + Scope E"]],
  predictors = c(
    "dign_culture_S",
    "country_scope_effect"
  ),
  outcome = "overall_word_count",
  data = combined_data
)
get_std_coef_se(
  models[["Dignity M3 Dignity x Scope E"]],
  predictors = c(
    "dign_culture_S",
    "country_scope_effect",
    "dign_culture_S:country_scope_effect"
  ),
  outcome = "overall_word_count",
  data = combined_data
)
