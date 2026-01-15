library(tidyverse)
library(patchwork)

### 1: Plots based on GWAS results -----------------------------------------------------------------
GWAS_data <- data.table::fread('Bernabeu_2021_processed.csv')

GWAS_rFM <- GWAS_data |>
  ggplot(aes(SD_index, rFM_estimate)) +
  annotate('rect', xmin = 0, xmax = 0.1, ymin = -Inf, ymax = Inf, color = NA, fill = 'red', alpha = 0.2) +
  geom_hline(yintercept = 0, lty = 2) +
  geom_point(size = 1.5) +
  theme_classic() +
  coord_cartesian(ylim = c(0.6, 1)) +
  labs(y = 'Intersexual genetic\ncorrelation', x = 'SD index')

### Now for the number of SNPs with dimorphic effects
GWAS_loci <- GWAS_data |>
  ggplot(aes(SD_index, sdSNPs_LD)) +
  annotate('rect', xmin = 0, xmax = 0.1, ymin = -1, ymax = Inf, color = NA, fill = 'red', alpha = 0.2) +
  geom_point(size = 1.5) +
  theme_classic() +
  coord_cartesian() +
  scale_y_continuous(trans = 'log1p', breaks = c(0, 3, 10, 30, 100)) +
  labs(y = 'Number of SD loci', x = 'SD index')

## 2: Poissant data replotted
poissant <- data.table::fread('Poissant_2010_processed.csv')

poissant_rFM <- poissant |>
  ggplot(aes(SD, rMF)) +
  annotate('rect', xmin = 0, xmax = 0.1, ymin = -Inf, ymax = Inf, color = NA, fill = 'red', alpha = 0.2) +
  geom_point(size = 1.5) +
  theme_classic() +
  coord_cartesian(xlim = c(0, 3.2), ylim = c(-1, 1.6)) +
  labs(y = 'Intersexual\ngenetic correlation', x = 'SD index')

## 3: Wouter's knock-out data
IMPC <- data.table::fread('vdBijl_2021_processed.csv')

IMPC_rFM <- IMPC |>
  ggplot(aes(sd_index, rMF)) +
  annotate('rect', xmin = 0, xmax = 0.1, ymin = -Inf, ymax = Inf, color = NA, fill = 'red', alpha = 0.2) +
  geom_point(size = 1.5) +
  theme_classic() +
  coord_cartesian() +
  labs(y = 'Intersexual correlation\nin knock-out effects', x = 'SD index')

## Combine into one figure
(
  (
    (poissant_rFM) +
      (IMPC_rFM + xlim(0, 1)) +
      (GWAS_rFM + xlim(0, 1)) +
      (GWAS_loci + xlim(0, 1))) &
    theme(plot.caption = element_text(hjust = 0))
) +
  plot_layout(nrow = 2) +
  plot_annotation(
    tag_level = 'A',
    caption = paste0(
      'Figure X: Monomorphic traits commonly show evidence of sex-specific architectures. ',
      'A) The intersexual genetic correlation for 375 estimates across 39 species, ',
      'compiled by Poissant, Wilson & Coltman (2010). ',
      'B) The intersexual correlation in knock-out effects in 202 mouse traits, ',
      'from estimates by Van der Bijl & Mank (2021). ',
      'C) The intersexual genetic correlation estimated by sex-stratified GWAS on 83 human traits ',
      'from Bernabeu et al. (2021). ',
      'D) Number of loci with sexually dimorphic effect, as LD clumped SNPs from GWAS data, ',
      'data source as in C. ',
      'Approximate region of monomorphism (SD index < 0.1) indicated in red.'
    ) |> str_wrap(width = 160)
  )


