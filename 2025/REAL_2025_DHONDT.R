################################################################################
# VOLBY 2025 - 14 KRAJŮ (D'Hondtova metoda)
################################################################################

# 1. NASTAVENÍ PRACOVNÍ SLOŽKY
library(here)
setwd(here("2025"))
library(sf)
library(tidyverse)

# 2. POMOCNÉ FUNKCE
# ------------------------------------------------------------------------------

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

# 4. VOLEBNÍ DATA (2025)
# ------------------------------------------------------------------------------
vysledky_raw <- read.csv("VOLBY 2025.csv")
klic_stran <- read.csv("klic_stran_2025.csv")
zahr_okrsky <- read.csv("Zahranicni okrsky.csv")

zahr_map <- zahr_okrsky %>%
  mutate(novy_region_zahr = case_when(
    STAT %in% c("Andorra", "Belgie", "Francie", "Irsko", "Lucembursko", "Monako", "Nizozemsko", "Portugalsko", "Španělsko", "Spojené království") ~ 141,
    SVETADIL == "EVROPA" ~ 116,
    SVETADIL == "AMERIKA" ~ 27,
    TRUE ~ 19
  ))

vysledky_kraje_raw <- vysledky_raw %>%
  filter(TYP_FORM == 2) %>%
  filter(!is.na(POC_HLASU)) %>%
  mutate(prefix = floor(OKRES / 100)) %>%
  left_join(mapa_kraje_ids, by = "prefix") %>%
  left_join(zahr_map %>% select(OKRSEK, novy_region_zahr), by = "OKRSEK") %>%
  mutate(novy_region = ifelse(prefix == 99, novy_region_zahr, novy_region)) %>%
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
  filter((STRANA == "SPOLU" & procenta_hlasu >= 15) |
    (STRANA != "SPOLU" & procenta_hlasu >= 5)) %>%
  pull(STRANA)

celkem_hlasu_cr <- sum(vysledky_kraje_raw$pocet_hlasu)

hlasy_kraje_pro_m <- vysledky_kraje_raw %>%
  group_by(novy_region) %>%
  summarise(platne_hlasy = sum(pocet_hlasu, na.rm = TRUE), .groups = "drop")

set.seed(2025)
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
cat("\n--- FINÁLNÍ VÝSLEDKY REALITA (2025 d'Hondt) ---\n")
print(vysledky_final %>% arrange(desc(celkem)))

# Gallagherův index
gallagher_real <- vysledky_final %>%
  full_join(soucty_hlasu_vse %>% select(STRANA, procenta_hlasu), by = "STRANA") %>%
  mutate(celkem = replace_na(celkem, 0)) %>%
  summarise(
    lsq = sqrt(0.5 * sum((procenta_hlasu - (celkem / sum(celkem) * 100))^2))
  )

cat("\n--- Gallagherův index ---\n")
cat("LSq:", round(gallagher_real$lsq, 3), "\n")

if (!dir.exists("csv_real_2025")) dir.create("csv_real_2025")
write.csv(regionalni_final, "csv_real_2025/vysledky_real_2025_stary_dhondt.csv", row.names = FALSE)

# EXPORTY PRO final_analyzy.R
if (!dir.exists("csv_merged_id")) dir.create("csv_merged_id")

export_mandaty_real <- vysledky_final %>%
  mutate(map_nuts_ok = TRUE)

export_regionalni_real <- regionalni_final %>%
  mutate(map_nuts_ok = TRUE)

write.csv(export_mandaty_real, "csv_merged_id/simulace_mandaty_real_dhondt_2025.csv", row.names = FALSE)
write.csv(export_regionalni_real, "csv_merged_id/simulace_regionalni_real_dhondt_2025.csv", row.names = FALSE)

cat("\n--- HOTOVO. Data pro final_analyzy.R uložena do csv_merged_id/ ---\n")
