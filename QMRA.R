library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)

setwd('~/Desktop')
df = read.csv('MC_QMRA.csv')
str(df)

#-------------------------------------------------------------------------------
# Histograms and density distributions. 

p_dose = ggplot(df, aes(x = Dose)) + 
  geom_histogram(aes(y = after_stat(density)), 
                 binwidth = 25, fill = '#427A76', color = "black") +
  labs(
    y = 'Frequency',
    x = 'Dose (CFU)',
    title = 'Distribution of Simulated Doses'
  ) +
  scale_x_continuous(limits = c(0, 1000)) +
  theme_classic() + 
  geom_density(color = 'red3', size = 1)


p_inf = ggplot(df, aes(x = `24.7 CFU/100 mL`)) + 
  geom_histogram(aes(y = after_stat(density)), 
                 fill = '#427A76', color = "black") +
  labs(
    y = 'Frequency',
    x = 'Probability of Infection',
    title = 'Distribution of Individual Infection Probabilities'
  ) +
  # scale_x_continuous(breaks = c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60)) +
  theme_classic() + 
  geom_density(color = 'red3', size = 1)

p_dose + p_inf + plot_layout(ncol = 1)


#-------------------------------------------------------------------------------
# Boxplot

colnames(df) <- c('Infected',
                  "24.7 CFU/100 mL",
                  'Dose',
                  "15 CFU/100 mL",
                  "30 CFU/100 mL",
                  "50 CFU/100 mL",
                  "75 CFU/100 mL",
                  "100 CFU/100 mL")

probs = c("15 CFU/100 mL", "30 CFU/100 mL", "50 CFU/100 mL", "75 CFU/100 mL",
          "100 CFU/100 mL")
probabilities = df[probs]
median(df[['100 CFU/100 mL']])

df_long <- pivot_longer(
  probabilities,
  cols = everything(),
  names_to = "Concentration",
  values_to = "Probability")

ggplot(df_long, aes(x = Concentration, y = Probability, fill = Concentration)) +
  geom_boxplot(outlier.shape = NA) +
  labs(
    x = expression(paste("E. coli Concentration (CFU/100 mL)")),
    y = "Probability of Infection",
    title = "Distribution of Infection Probability by E. coli Concentration"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(hjust = 1),
    legend.position = "none"
  ) +
  scale_fill_manual(values = c('#427A76', '#427A76', '#427A76','#427A76','#427A76'),
                    labels = probs) +
  scale_x_discrete(limits = probs,
                   labels = c("15 CFU/100 mL" = '15',
                              "30 CFU/100 mL" = '30',
                              "50 CFU/100 mL" = '50',
                              "75 CFU/100 mL" = '75',
                              "100 CFU/100 mL" = '100')) + 
  scale_y_continuous(limits = c(0.0, 0.05))

df[df$`24.7 CFU/100 mL` > 0.7,]
  