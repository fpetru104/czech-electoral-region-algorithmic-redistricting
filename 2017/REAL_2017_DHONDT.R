################################################################################
# VOLBY 2017 - 14 KRAJŮ (D'Hondtova metoda)
################################################################################

# 1. NASTAVENÍ PRACOVNÍ SLOŽKY
library(here)
setwd(here("2017"))
library(sf)
library(tidyverse)

# 2. POMOCNÉ FUNKCE
# ------------------------------------------------------------------------------

# Přidělení mandátů regionům
prideli_mandaty_regionum <- function(data_reg, celkem_hlasu) {
  rmc <- round(celkem_hlasu / 200)

  df <- data_reg %>%
    mutate(
      m_zaklad = floor(platne_hlasy / rmc),
      zbytek_v = platne_hlasy %% rmc
    )

  zbyva_m <- 200 - sum(df$m_zaklad)
  if (!is.na(zbyva_m) && zbyva_m > 0) {
    df <- df %>%
      mutate(los = runif(n())) %>%
      arrange(desc(zbytek_v), desc(los))

    limit <- min(zbyva_m, nrow(df))
    df$m_zaklad[1:limit] <- df$m_zaklad[1:limit] + 1
  }
  return(df %>% select(novy_region, mandaty_kraj = m_zaklad))
}

vypocitej_skrutinium <- function(vysledky_reg, mandaty_reg) {
  vysledky_reg %>%
    left_join(mandaty_reg, by = "novy_region") %>%
    group_by(novy_region) %>%
    group_modify(~ {
      n_m <- .x$mandaty_kraj[1]
      if (is.na(n_m) || n_m == 0) {
        return(mutate(.x, celkem_reg = 0))
      }

      podily <- expand_grid(STRANA = .x$STRANA, divisor = 1:n_m) %>%
        left_join(.x %>% select(STRANA, pocet_hlasu), by = "STRANA") %>%
        mutate(
          quotient = round(pocet_hlasu / divisor, 2),
          los = runif(n())
        ) %>%
        arrange(desc(quotient), desc(pocet_hlasu), desc(los)) %>%
        slice(1:n_m) %>%
        count(STRANA, name = "celkem_reg")

      .x %>%
        left_join(podily, by = "STRANA") %>%
        mutate(celkem_reg = replace_na(celkem_reg, 0))
    }) %>%
    ungroup()
}

# 3. MAPOVÁNÍ NÁZVŮ KRAJŮ
mapa_kraje_ids <- data.frame(
  prefix = c(11, 21, 31, 32, 41, 42, 51, 52, 53, 61, 62, 71, 72, 81),
  novy_region = c(19, 27, 35, 43, 51, 60, 78, 86, 94, 108, 116, 124, 132, 141),
  nazev_kraje = c(
    "Praha", "Středočeský", "Jihočeský", "Plzeňský", "Karlovarský",
    "Ústecký", "Liberecký", "Královéhradecký", "Pardubický",
    "Vysočina", "Jihomoravský", "Olomoucký", "Zlínský", "Moravskoslezský"
  )
)

# 4. VOLEBNÍ DATA (2017)
# ------------------------------------------------------------------------------
vysledky_raw <- read.csv("VOLBY 2017.csv")
klic_stran <- read.csv("klic_stran_2017.csv")

vysledky_kraje_raw <- vysledky_raw %>%
  filter(TYP_FORM == 2) %>%
  filter(!is.na(POC_HLASU)) %>%
  mutate(prefix = floor(OKRES / 100)) %>%
  left_join(mapa_kraje_ids, by = "prefix") %>%
  # Zahraniční hlasy v 2017 spadají pod Středočeský kraj (27)
  mutate(novy_region = ifelse(prefix == 99, 27, novy_region)) %>%
  filter(!is.na(novy_region)) %>%
  group_by(novy_region, KSTRANA) %>%
  summarise(pocet_hlasu = sum(POC_HLASU, na.rm = TRUE), .groups = "drop") %>%
  left_join(klic_stran, by = "KSTRANA") %>%
  rename(STRANA = ZKRATKA)

# Uzavírací klauzule
soucty_hlasu_vse <- vysledky_kraje_raw %>%
  group_by(STRANA) %>%
  summarise(hlasy_celkem = sum(pocet_hlasu), .groups = "drop") %>%
  mutate(procenta_hlasu = hlasy_celkem / sum(hlasy_celkem) * 100)

postupujici <- soucty_hlasu_vse %>%
  filter(procenta_hlasu >= 5) %>%
  pull(STRANA)

celkem_hlasu_cr <- sum(vysledky_kraje_raw$pocet_hlasu)

hlasy_kraje_pro_m <- vysledky_kraje_raw %>%
  group_by(novy_region) %>%
  summarise(platne_hlasy = sum(pocet_hlasu, na.rm = TRUE), .groups = "drop")

set.seed(2017)
mandaty_regionum <- prideli_mandaty_regionum(hlasy_kraje_pro_m, celkem_hlasu_cr)

vysledky_loop <- vysledky_kraje_raw %>%
  filter(STRANA %in% postupujici) %>%
  group_by(novy_region) %>%
  mutate(procenta_v_regionu = pocet_hlasu / sum(pocet_hlasu) * 100) %>%
  ungroup()

regionalni_final <- vypocitej_skrutinium(vysledky_loop, mandaty_regionum) %>%
  mutate(sim_id = 1) %>%
  select(sim_id, novy_region, STRANA, pocet_hlasu, procenta_v_regionu, celkem_reg) %>%
  left_join(mandaty_regionum, by = "novy_region") %>%
  left_join(mapa_kraje_ids %>% select(novy_region, nazev_kraje), by = "novy_region")

vysledky_final <- regionalni_final %>%
  group_by(sim_id, STRANA) %>%
  summarise(celkem = sum(celkem_reg), .groups = "drop")

# 7. FINÁLNÍ ANALÝZA A VÝSTUPY
tabulka_simulaci <- vysledky_final %>% pivot_wider(names_from = STRANA, values_from = celkem)
min_max_mandaty <- vysledky_final %>%
  group_by(STRANA) %>%
  summarise(Min_Mandaty = min(celkem), Max_Mandaty = max(celkem), Prumer_Mandaty = mean(celkem), .groups = "drop")

cat("\n--- FINÁLNÍ VÝSLEDKY REALITA (2017 d'Hondt) ---\n")
print(min_max_mandaty %>% arrange(desc(Prumer_Mandaty)))

tabulka_regionalni_zisky <- regionalni_final %>%
  group_by(nazev_kraje, STRANA) %>%
  summarise(prumer_mandatu = mean(celkem_reg), .groups = "drop") %>%
  pivot_wider(names_from = STRANA, values_from = prumer_mandatu, values_fill = 0)
cat("\n--- ZISKY STRAN V KRAJÍCH ---\n")
print(tabulka_regionalni_zisky)

tabulka_efektivni_prahy <- regionalni_final %>%
  group_by(sim_id, novy_region) %>%
  summarise(m = first(mandaty_kraj), nazev_kraje = first(nazev_kraje), .groups = "drop") %>%
  mutate(eff_threshold = 75 / (m + 1)) %>%
  group_by(novy_region) %>%
  summarise(Kraj = first(nazev_kraje), Mandaty_kraj = first(m), Efektivni_Prah = mean(eff_threshold), .groups = "drop")
cat("\n--- EFEKTIVNÍ PRAHY KRAJŮ ---\n")
print(tabulka_efektivni_prahy)

# Exporty do CSV
if (dir.exists("csv_real")) unlink("csv_real", recursive = TRUE)
dir.create("csv_real")

tabulka_vse_detail <- regionalni_final %>%
  select(sim_id, nazev_kraje, STRANA, celkem_reg) %>%
  pivot_wider(names_from = STRANA, values_from = celkem_reg, values_fill = 0) %>%
  arrange(sim_id, nazev_kraje)
write.csv(tabulka_vse_detail, "csv_real/vysledky_regionalni_detail_real_2017_zakon.csv", row.names = FALSE)

tabulka_prahy_detail <- regionalni_final %>%
  group_by(sim_id, novy_region) %>%
  summarise(Kraj = first(nazev_kraje), m = first(mandaty_kraj), .groups = "drop") %>%
  mutate(eff_threshold = 75 / (m + 1))
write.csv(tabulka_prahy_detail, "csv_real/vysledky_prahy_detail_real_2017_zakon.csv", row.names = FALSE)

# Gallagherův index
gallagher_real <- vysledky_final %>%
  full_join(soucty_hlasu_vse %>% select(STRANA, procenta_hlasu), by = "STRANA") %>%
  mutate(celkem = replace_na(celkem, 0)) %>%
  summarise(
    lsq = sqrt(0.5 * sum((procenta_hlasu - (celkem / sum(celkem) * 100))^2))
  )

cat("\n--- Gallagherův index ---\n")
cat("LSq:", round(gallagher_real$lsq, 3), "\n")

# EXPORTY PRO final_analyzy.R
if (!dir.exists("csv_merged_id")) dir.create("csv_merged_id")

export_mandaty_real <- vysledky_final %>%
  mutate(map_nuts_ok = TRUE)

export_regionalni_real <- regionalni_final %>%
  mutate(map_nuts_ok = TRUE)

write.csv(export_mandaty_real, "csv_merged_id/simulace_mandaty_real_dhondt_2017.csv", row.names = FALSE)
write.csv(export_regionalni_real, "csv_merged_id/simulace_regionalni_real_dhondt_2017.csv", row.names = FALSE)

cat("\n--- HOTOVO. Data pro final_analyzy.R uložena do csv_merged_id/ ---\n")
