################################################################################
# VOLBY 2025 - 14 KRAJŮ (simulace na 2 skrutiniích dle reformy 2021)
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
  # --- I. SKRUTINIUM ---
  skr1 <- vysledky_reg %>%
    left_join(mandaty_reg, by = "novy_region") %>%
    group_by(novy_region) %>%
    mutate(
      kvota = round(sum(pocet_hlasu) / (mandaty_kraj + 2)),
      m1 = floor(pocet_hlasu / kvota),
      zbytek_h = pocet_hlasu %% kvota
    ) %>%
    group_modify(~ {
      m_kraj_limit <- .x$mandaty_kraj[1]
      if (sum(.x$m1) > m_kraj_limit) {
        prebytek <- sum(.x$m1) - m_kraj_limit
        .x <- .x %>%
          mutate(los = runif(n())) %>%
          arrange(zbytek_h, pocet_hlasu, los)
        for (j in 1:nrow(.x)) {
          if (prebytek <= 0) break
          if (.x$m1[j] > 0) {
            .x$m1[j] <- .x$m1[j] - 1
            prebytek <- prebytek - 1
          }
        }
      }
      return(.x)
    }) %>%
    ungroup()

  skr1$m1[is.na(skr1$m1)] <- 0
  mandaty_do_2s <- 200 - sum(skr1$m1)

  # --- II. SKRUTINIUM ---
  vstupy_2s <- skr1 %>%
    mutate(h_do_2s = ifelse(m1 == 0, pocet_hlasu, zbytek_h)) %>%
    group_by(STRANA) %>%
    summarise(
      h_zb_total = sum(h_do_2s, na.rm = TRUE),
      hlasy_celorepublikove = first(hlasy_celkem),
      .groups = "drop"
    )

  rvc <- if (sum(vstupy_2s$h_zb_total) > 0) round(sum(vstupy_2s$h_zb_total) / (mandaty_do_2s + 1)) else 1

  vystup_2s <- vstupy_2s %>%
    mutate(
      m2_total = floor(h_zb_total / rvc),
      zbytek_rvc = h_zb_total %% rvc
    )

  aktualni_m2 <- sum(vystup_2s$m2_total)

  if (aktualni_m2 < mandaty_do_2s) {
    doplnit <- mandaty_do_2s - aktualni_m2
    vystup_2s <- vystup_2s %>%
      mutate(los = runif(n())) %>%
      arrange(desc(zbytek_rvc), desc(h_zb_total), desc(hlasy_celorepublikove), desc(los))
    vystup_2s$m2_total[1:doplnit] <- vystup_2s$m2_total[1:doplnit] + 1
  } else if (aktualni_m2 > mandaty_do_2s) {
    odebrat <- aktualni_m2 - mandaty_do_2s
    vystup_2s <- vystup_2s %>%
      mutate(los = runif(n())) %>%
      arrange(zbytek_rvc, hlasy_celorepublikove, los)
    for (j in 1:nrow(vystup_2s)) {
      if (odebrat <= 0) break
      if (vystup_2s$m2_total[j] > 0) {
        vystup_2s$m2_total[j] <- vystup_2s$m2_total[j] - 1
        odebrat <- odebrat - 1
      }
    }
  }

  vystup_2s_detail <- skr1 %>%
    select(novy_region, STRANA, zbytek_h) %>%
    left_join(vystup_2s %>% select(STRANA, m2_total), by = "STRANA") %>%
    group_by(STRANA) %>%
    mutate(los = runif(n())) %>%
    arrange(desc(zbytek_h), desc(los)) %>%
    mutate(m2 = ifelse(row_number() <= m2_total, 1, 0)) %>%
    ungroup()

  regionalni_vysledky <- skr1 %>%
    left_join(vystup_2s_detail %>% select(novy_region, STRANA, m2), by = c("novy_region", "STRANA")) %>%
    mutate(
      m2 = replace_na(m2, 0),
      celkem_reg = m1 + m2
    )

  return(regionalni_vysledky)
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

# Mapování zahraničních oblastí pro 2025 dle losu
# Oblast 1 (Západní Evropa) -> Moravskoslezský (141)
# Oblast 2 (Ostatní Evropa) -> Jihomoravský (116)
# Oblast 3 (Amerika) -> Středočeský (27)
# Oblast 4 (Zbytek světa) -> Praha (19)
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
  # Zpracování zahraničních hlasů (nově pro 2025)
  left_join(zahr_map %>% select(OKRSEK, novy_region_zahr), by = "OKRSEK") %>%
  mutate(novy_region = ifelse(prefix == 99, novy_region_zahr, novy_region)) %>%
  filter(!is.na(novy_region)) %>%
  group_by(novy_region, KSTRANA) %>%
  summarise(pocet_hlasu = sum(POC_HLASU, na.rm = TRUE), .groups = "drop") %>%
  left_join(klic_stran, by = "KSTRANA") %>%
  rename(STRANA = ZKRATKA)

soucty_hlasu_vse <- vysledky_kraje_raw %>%
  group_by(STRANA) %>%
  summarise(hlasy_celkem = sum(pocet_hlasu), .groups = "drop") %>%
  mutate(procenta_hlasu = hlasy_celkem / sum(hlasy_celkem) * 100)

postupujici <- soucty_hlasu_vse %>%
  filter((STRANA == "SPOLU" & procenta_hlasu >= 11) |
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
  left_join(soucty_hlasu_vse %>% select(STRANA, hlasy_celkem), by = "STRANA") %>%
  group_by(novy_region) %>%
  mutate(procenta_v_regionu = pocet_hlasu / sum(pocet_hlasu) * 100) %>%
  ungroup()

regionalni_final <- vypocitej_skrutinium(vysledky_loop, mandaty_regionum) %>%
  mutate(sim_id = 1) %>%
  select(sim_id, novy_region, STRANA, pocet_hlasu, procenta_v_regionu, m1, m2, celkem_reg, hlasy_celkem) %>%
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

cat("\n--- VÝSLEDKY REALITA (2025) ---\n")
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
if (dir.exists("csv_real_2025")) unlink("csv_real_2025", recursive = TRUE)
dir.create("csv_real_2025")

tabulka_vse_detail <- regionalni_final %>%
  select(sim_id, nazev_kraje, STRANA, m1, m2, celkem_reg) %>%
  pivot_wider(names_from = STRANA, values_from = c(m1, m2, celkem_reg), values_fill = 0)
write.csv(tabulka_vse_detail, "csv_real_2025/vysledky_regionalni_detail_real_2025_zakon.csv", row.names = FALSE)

tabulka_prahy_detail <- regionalni_final %>%
  group_by(sim_id, novy_region) %>%
  summarise(Kraj = first(nazev_kraje), m = first(mandaty_kraj), .groups = "drop") %>%
  mutate(eff_threshold = 75 / (m + 1))
write.csv(tabulka_prahy_detail, "csv_real_2025/vysledky_prahy_detail_real_2025_zakon.csv", row.names = FALSE)

cat("\n--- ROZDĚLENÍ MANDÁTŮ MEZI SKRUTINIA ---\n")
cat("1. skrutinium (kraje):  ", sum(regionalni_final$m1, na.rm = TRUE), " mandátů\n")
cat("2. skrutinium (celostátní): ", sum(regionalni_final$m2, na.rm = TRUE), " mandátů\n")
cat("------------------------------------------\n")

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

write.csv(export_mandaty_real, "csv_merged_id/simulace_mandaty_real_2skrut_2025.csv", row.names = FALSE)
write.csv(export_regionalni_real, "csv_merged_id/simulace_regionalni_real_2skrut_2025.csv", row.names = FALSE)

cat("\n--- HOTOVO. Data pro final_analyzy.R uložena do csv_merged_id/ ---\n")
