# ==============================================================================
# FINAL_ANALYZY.R
# Hromadná analýza výsledků simulací redistrictingu a reálných výsledků voleb (2013 - 2025)
# Organizováno podle výzkumných otázek (VO1 - VO5) empirické části diplomové práce
# ==============================================================================

library(tidyverse)
library(here)

# ==============================================================================
# 1. NASTAVENÍ PROSTŘEDÍ A NAČTENÍ DAT
# ==============================================================================
rm(list = ls())
setwd(here())

roky <- c(2013, 2017, 2021, 2025)
metody <- c("dhondt", "2skrut", "real_dhondt", "real_2skrut")

nacti_data <- function(rok, metoda, typ_dat) {
  cesta <- paste0(rok, "/csv_merged_id/simulace_", typ_dat, "_", metoda, "_", rok, ".csv")
  if (file.exists(cesta)) {
    df <- read.csv(cesta)
    df$rok <- rok
    df$metoda <- metoda
    if (!"map_nuts_ok" %in% colnames(df)) {
      df$map_nuts_ok <- TRUE
    }
    return(df)
  }
  return(NULL)
}

nacti_hlasy <- function(rok) {
  cesta <- paste0(rok, "/csv_merged_id/soucty_hlasu_", rok, ".csv")
  if (file.exists(cesta)) {
    df <- read.csv(cesta)
    df$rok <- rok
    return(df)
  }
  return(NULL)
}

cat("Načítám podkladová data ze simulací a reálných voleb...\n")
hlasy_vse <- bind_rows(lapply(roky, nacti_hlasy))
mandaty_vse <- bind_rows(lapply(metody, function(m) {
  bind_rows(lapply(roky, function(r) nacti_data(r, m, "mandaty")))
}))
reg_vse <- bind_rows(lapply(metody, function(m) {
  bind_rows(lapply(roky, function(r) nacti_data(r, m, "regionalni")))
}))
cat("Data byla úspěšně načtena do paměti.\n\n")

# ==============================================================================
# 2. POMOCNÉ FUNKCE A MAPOVÁNÍ METOD
# ==============================================================================
mapuj_metodu <- function(metoda, rok) {
  case_when(
    metoda == "2skrut" ~ "2 skrutinia (simulace)",
    metoda == "dhondt" ~ "D'Hondt (simulace)",
    metoda == "real_2skrut" & rok %in% c(2013, 2017) ~ "2 skrutinia (přepočet)",
    metoda == "real_2skrut" & rok %in% c(2021, 2025) ~ "2 skrutinia (realita)",
    metoda == "real_dhondt" & rok %in% c(2013, 2017) ~ "D'Hondt (realita)",
    metoda == "real_dhondt" & rok %in% c(2021, 2025) ~ "D'Hondt (přepočet)",
    TRUE ~ metoda
  )
}

metoda_order <- c("2 skrutinia (simulace)", "D'Hondt (simulace)", "2 skrutinia (realita)", "2 skrutinia (přepočet)", "D'Hondt (realita)", "D'Hondt (přepočet)")


# ==============================================================================
# VO1: Jak efektivně odstraňují srovnávané modely (současný zákon vs. vytvořené simulace)
#      malapportionment a nerovnost váhy voličského hlasu?
# ==============================================================================
cat("Generuji data pro VO1...\n")

# --- Tabulka 5: Demografický vývoj a odchylky počtu registrovaných voličů ve 14 reálných krajích ČR od teoretického populačního ideálu ---
mapa_kraje_ids <- data.frame(
  prefix = c(11, 21, 31, 32, 41, 42, 51, 52, 53, 61, 62, 71, 72, 81),
  nazev_kraje = c(
    "Praha", "Středočeský", "Jihočeský", "Plzeňský", "Karlovarský",
    "Ústecký", "Liberecký", "Královéhradecký", "Pardubický",
    "Vysočina", "Jihomoravský", "Olomoucký", "Zlínský", "Moravskoslezský"
  )
)

odchylky_real_kraje <- list()

for (r in roky) {
  cesta_volici <- file.path(as.character(r), paste0("volici ", r, ".csv"))
  if (file.exists(cesta_volici)) {
    volici_raw <- read.csv(cesta_volici)
    volici_kraje <- volici_raw
    if ("TYP_FORM" %in% colnames(volici_kraje)) {
      volici_kraje <- volici_kraje %>% filter(TYP_FORM == 1)
    }
    volici_kraje <- volici_kraje %>%
      mutate(prefix = floor(OKRES / 100)) %>%
      filter(prefix %in% mapa_kraje_ids$prefix) %>%
      group_by(prefix) %>%
      summarise(volici = sum(VOL_SEZNAM, na.rm = TRUE), .groups = "drop") %>%
      left_join(mapa_kraje_ids, by = "prefix")

    celkem_volicu <- sum(volici_kraje$volici)
    ideal <- celkem_volicu / 14

    volici_kraje <- volici_kraje %>%
      mutate(
        odchylka = (volici - ideal) / ideal * 100,
        abs_odchylka = abs(odchylka)
      )

    prumerna_abs_odchylka <- mean(volici_kraje$abs_odchylka)
    maximalni_abs_odchylka <- max(volici_kraje$abs_odchylka)
    nejvetsi_kraj <- volici_kraje %>% filter(abs_odchylka == maximalni_abs_odchylka)

    odchylky_real_kraje[[as.character(r)]] <- data.frame(
      Rok = r,
      Celkem_Volicu = celkem_volicu,
      Idealni_Kraj = round(ideal),
      Prumerna_Abs_Odchylka_pct = prumerna_abs_odchylka,
      Max_Abs_Odchylka_pct = maximalni_abs_odchylka,
      Kraj_s_Max = nejvetsi_kraj$nazev_kraje[1]
    )
  }
}

tabulka_5_df <- bind_rows(odchylky_real_kraje) %>%
  mutate(
    `Průměrná Abs. Odchylka %` = sprintf("%.2f %%", Prumerna_Abs_Odchylka_pct),
    `Max. Abs. Odchylka %` = sprintf("%.2f %%", Max_Abs_Odchylka_pct)
  ) %>%
  mutate(
    `Průměrná Abs. Odchylka %` = gsub("\\.", ",", `Průměrná Abs. Odchylka %`),
    `Max. Abs. Odchylka %` = gsub("\\.", ",", `Max. Abs. Odchylka %`)
  ) %>%
  select(
    Rok,
    `Voliči` = Celkem_Volicu,
    `Ideální Kraj` = Idealni_Kraj,
    `Průměrná Abs. Odchylka %`,
    `Max. Abs. Odchylka %`,
    `Kraj s Max. Odchylkou` = Kraj_s_Max
  )

# --- Tabulka 6: Velikostní rozdíly mezi volebními obvody v simulovaných a reálných modelech ---
tabulka_6_df <- reg_vse %>%
  filter(map_nuts_ok == TRUE) %>%
  group_by(rok, metoda, sim_id, novy_region) %>%
  summarise(velikost_obvodu_M = sum(celkem_reg), .groups = "drop") %>%
  group_by(rok, metoda, sim_id) %>%
  summarise(
    M_nejvetsi_kraj = max(velikost_obvodu_M),
    M_nejmensi_kraj = min(velikost_obvodu_M),
    rozdil_M_poměr = max(velikost_obvodu_M) / min(velikost_obvodu_M),
    .groups = "drop"
  ) %>%
  group_by(rok, metoda) %>%
  summarise(
    prumer_nejvetsi_kraj = mean(M_nejvetsi_kraj),
    prumer_nejmensi_kraj = mean(M_nejmensi_kraj),
    prumer_pomer_max_min = mean(rozdil_M_poměr),
    .groups = "drop"
  ) %>%
  mutate(Metoda = mapuj_metodu(metoda, rok)) %>%
  mutate(Metoda = factor(Metoda, levels = metoda_order)) %>%
  arrange(rok, Metoda) %>%
  select(
    Rok = rok,
    Metoda,
    `Průměr Největší Kraj` = prumer_nejvetsi_kraj,
    `Průměr Nejmenší Kraj` = prumer_nejmensi_kraj,
    `Průměr Poměr Max Min` = prumer_pomer_max_min
  )

# --- Tabulka 7: Srovnání prostorového malapportionmentu (MAL indexu) a počtu chybně alokovaných mandátů v reálných a simulovaných modelech ---
mal_kraje <- reg_vse %>%
  filter(map_nuts_ok == TRUE) %>%
  group_by(rok, metoda, sim_id, novy_region) %>%
  summarise(
    hlasy_kraj = sum(pocet_hlasu, na.rm = TRUE),
    mandaty_kraj = sum(celkem_reg, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(rok, metoda, sim_id) %>%
  mutate(
    podil_hlasu = hlasy_kraj / sum(hlasy_kraj, na.rm = TRUE),
    podil_mandatu = mandaty_kraj / sum(mandaty_kraj, na.rm = TRUE),
    abs_rozdil = abs(podil_hlasu - podil_mandatu),
    chybne_alokovano_abs = abs_rozdil * sum(mandaty_kraj, na.rm = TRUE)
  )

mal_index_vysledky <- mal_kraje %>%
  summarise(
    mal_index = (sum(abs_rozdil, na.rm = TRUE) / 2) * 100,
    celkem_chybne_mandatu = sum(chybne_alokovano_abs, na.rm = TRUE) / 2,
    .groups = "drop"
  )

tabulka_7_df <- mal_index_vysledky %>%
  group_by(rok, metoda) %>%
  summarise(
    prumerny_MAL = mean(mal_index),
    min_MAL = min(mal_index),
    max_MAL = max(mal_index),
    chybne_alokovanych_mandatu = mean(celkem_chybne_mandatu),
    .groups = "drop"
  ) %>%
  mutate(Metoda = mapuj_metodu(metoda, rok)) %>%
  mutate(Metoda = factor(Metoda, levels = metoda_order)) %>%
  arrange(rok, Metoda) %>%
  select(
    Rok = rok,
    Metoda,
    `Průměrný MAL` = prumerny_MAL,
    `Min MAL` = min_MAL,
    `Max MAL` = max_MAL,
    `Chybně Alokovaných Mandátů` = chybne_alokovanych_mandatu
  )

# --- Tabulka 8: Dlouhodobá stabilita simulovaných volebních obvodů v závislosti na zvolené odchylkové toleranci ---
nacti_stabilitu <- function(r) {
  path <- file.path(r, "csv_merged_id", paste0("simulace_stabilita_", r, ".csv"))
  if (!file.exists(path)) {
    warning("Soubor se stabilitou pro rok ", r, " nebyl nalezen.")
    return(NULL)
  }
  read.csv(path) %>% mutate(base_year = r)
}

vysledky_stab_vse <- bind_rows(lapply(c(2013, 2017, 2021), nacti_stabilitu))

if (nrow(vysledky_stab_vse) > 0) {
  tabulka_8_df <- vysledky_stab_vse %>%
    pivot_longer(cols = starts_with("dev_"), names_to = "target_year", values_to = "max_deviation") %>%
    mutate(target_year = as.numeric(gsub("dev_", "", target_year))) %>%
    filter(!is.na(max_deviation)) %>%
    group_by(base_year, target_year) %>%
    summarise(
      Pct_Stable_5 = mean(max_deviation <= 0.05) * 100,
      Pct_Stable_15 = mean(max_deviation <= 0.15) * 100,
      Avg_Max_Dev = mean(max_deviation) * 100,
      .groups = "drop"
    ) %>%
    mutate(
      `5% odchylka` = sprintf("%.2f %%", Pct_Stable_5),
      `15% odchylka` = sprintf("%.2f %%", Pct_Stable_15),
      `Prům. max. odchylka` = Avg_Max_Dev
    ) %>%
    mutate(
      `5% odchylka` = gsub("\\.", ",", `5% odchylka`),
      `15% odchylka` = gsub("\\.", ",", `15% odchylka`)
    ) %>%
    select(
      `Výchozí rok` = base_year,
      `Cílový rok` = target_year,
      `5% odchylka`,
      `15% odchylka`,
      `Prům. max. odchylka`
    )
} else {
  tabulka_8_df <- NULL
}


# ==============================================================================
# VO2: Zabraňuje algoritmicky optimalizovaná mapa volebních obvodů fenoménu porušení
#      logické sekvence výsledků, který produkuje současný volební systém?
# ==============================================================================
cat("Generuji data pro VO2...\n")

# --- Tabulka 9: Frekvence poškození jednotlivých politických stran paradoxem porušení logické sekvence ---
vypocitej_paradoxy <- function(df_mandaty, df_hlasy) {
  df_mandaty %>%
    left_join(df_hlasy %>% select(rok, STRANA, procenta_hlasu), by = c("rok", "STRANA")) %>%
    group_by(rok, metoda, sim_id, map_nuts_ok) %>%
    arrange(desc(procenta_hlasu), .by_group = TRUE) %>%
    mutate(
      max_mandaty_nizsich = lead(rev(cummax(rev(celkem))), default = -1),
      paradox = celkem < max_mandaty_nizsich
    ) %>%
    filter(paradox) %>%
    ungroup()
}

paradoxy_vysledky <- vypocitej_paradoxy(mandaty_vse, hlasy_vse)

paradoxy_strany_souhrn <- paradoxy_vysledky %>%
  group_by(rok, metoda, STRANA) %>%
  summarise(
    pocet_paradoxu = n(),
    .groups = "drop"
  )

tabulka_9_df <- paradoxy_strany_souhrn %>%
  filter(pocet_paradoxu > 0) %>%
  mutate(Model = mapuj_metodu(metoda, rok)) %>%
  mutate(Model = factor(Model, levels = metoda_order)) %>%
  arrange(rok, Model, desc(pocet_paradoxu)) %>%
  select(
    Rok = rok,
    Model,
    Strana = STRANA,
    Paradoxy = pocet_paradoxu
  )


# ==============================================================================
# VO3: Jak moc se změní efektivní volební práh a šance menších politických stran v
#      regionech při změně počtu a velikosti volebních obvodů?
# ==============================================================================
cat("Generuji data pro VO3...\n")

# --- Tabulka 10: Srovnání efektivního volebního prahu v krajích (v %) v simulovaném a reálném modelu v letech 2013–2025 ---
tabulka_10_df <- reg_vse %>%
  filter(map_nuts_ok == TRUE) %>%
  group_by(rok, metoda, sim_id, novy_region) %>%
  summarise(velikost_obvodu_M = sum(celkem_reg), .groups = "drop") %>%
  mutate(lijphart_T = 75 / (velikost_obvodu_M + 1)) %>%
  group_by(rok, metoda) %>%
  summarise(
    prumerny_efektivni_prah_pct = mean(lijphart_T),
    max_efektivni_prah_v_regionu = max(lijphart_T),
    min_efektivni_prah_v_regionu = min(lijphart_T),
    .groups = "drop"
  ) %>%
  mutate(Metoda = mapuj_metodu(metoda, rok)) %>%
  mutate(Metoda = factor(Metoda, levels = metoda_order)) %>%
  arrange(rok, Metoda) %>%
  select(
    Rok = rok,
    Metoda,
    `Průměr` = prumerny_efektivni_prah_pct,
    `Maximum` = max_efektivni_prah_v_regionu,
    `Minimum` = min_efektivni_prah_v_regionu
  )


# ==============================================================================
# VO4: Jaký integrační účinek mají algoritmické modely ve srovnání s reálnými volebními
#      výsledky? Nevede teoretická vyšší proporcionalita k větší roztříštěnosti
#      parlamentu a složitějším podmínkám pro vládní většinu?
# ==============================================================================
cat("Generuji data pro VO4...\n")

# --- Tabulka 11: Analýza disproporcionality volebního systému pomocí Gallagherova indexu (LSq) ---
vypocitej_gallagher <- function(df_mandaty, df_hlasy) {
  df_mandaty %>%
    left_join(df_hlasy %>% select(rok, STRANA, procenta_hlasu), by = c("rok", "STRANA")) %>%
    mutate(celkem = replace_na(celkem, 0)) %>%
    group_by(rok, metoda, sim_id, map_nuts_ok) %>%
    summarise(
      lsq = sqrt(0.5 * sum((procenta_hlasu - (celkem / sum(celkem) * 100))^2, na.rm = TRUE)),
      .groups = "drop"
    )
}

gallagher_vysledky <- vypocitej_gallagher(mandaty_vse, hlasy_vse)

tabulka_11_df <- gallagher_vysledky %>%
  group_by(rok, metoda) %>%
  summarise(
    prumer_LSQ = mean(lsq, na.rm = TRUE),
    min_LSQ = min(lsq, na.rm = TRUE),
    max_LSQ = max(lsq, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Metoda = mapuj_metodu(metoda, rok)) %>%
  mutate(Metoda = factor(Metoda, levels = metoda_order)) %>%
  arrange(rok, Metoda) %>%
  select(
    Rok = rok,
    Metoda,
    `Průměr LSq` = prumer_LSQ,
    `Min LSq` = min_LSQ,
    `Max LSq` = max_LSQ
  )

# --- Tabulka 12: Efektivní (ENP) a reálný počet politických stran zastoupených v Poslanecké sněmovně (2013–2025) ---
integracni_ucinky <- mandaty_vse %>%
  filter(map_nuts_ok == TRUE) %>%
  filter(celkem > 0) %>%
  group_by(rok, metoda, sim_id) %>%
  mutate(podil_mandatu = celkem / sum(celkem)) %>%
  summarise(
    enp = 1 / sum(podil_mandatu^2),
    pocet_stran_v_parlamentu = n(),
    .groups = "drop"
  ) %>%
  group_by(rok, metoda) %>%
  summarise(
    prumerny_ENP = mean(enp),
    prumerny_pocet_stran = mean(pocet_stran_v_parlamentu),
    .groups = "drop"
  )

tabulka_12_df <- integracni_ucinky %>%
  mutate(Metoda = mapuj_metodu(metoda, rok)) %>%
  mutate(Metoda = factor(Metoda, levels = metoda_order)) %>%
  arrange(rok, Metoda) %>%
  select(
    Rok = rok,
    Metoda,
    `Efektivní počet stran` = prumerny_ENP,
    `Reálný počet stran` = prumerny_pocet_stran
  ) %>%
  mutate(
    `Reálný počet stran` = as.integer(round(`Reálný počet stran`))
  )

# --- Tabulky 13 až 16: Mandátové projekce na konkrétní volby (2013, 2017, 2021, 2025) ---
vytvor_projekci_roku <- function(rok_val) {
  df_rok <- mandaty_vse %>% filter(rok == rok_val)

  souhrn <- df_rok %>%
    group_by(metoda, STRANA) %>%
    summarise(
      avg = mean(celkem),
      min_val = min(celkem),
      max_val = max(celkem),
      .groups = "drop"
    )

  souhrn_fmt <- souhrn %>%
    mutate(
      hodnota = case_when(
        metoda %in% c("2skrut", "dhondt") ~ sprintf("%.2f (%d–%d)", avg, min_val, max_val),
        metoda %in% c("real_2skrut", "real_dhondt") ~ sprintf("%d", as.integer(round(avg))),
        TRUE ~ as.character(avg)
      )
    )

  souhrn_fmt$hodnota <- gsub("\\.", ",", souhrn_fmt$hodnota)

  pivot_df <- souhrn_fmt %>%
    select(STRANA, metoda, hodnota) %>%
    pivot_wider(names_from = metoda, values_from = hodnota, values_fill = "0")

  sloupce <- c("2skrut", "dhondt", "real_2skrut", "real_dhondt")
  for (s in sloupce) {
    if (!s %in% colnames(pivot_df)) {
      pivot_df[[s]] <- "0"
    }
  }

  poradi_stran <- souhrn %>%
    filter(metoda == "real_dhondt") %>%
    arrange(desc(avg)) %>%
    pull(STRANA)

  vsechny_strany <- unique(pivot_df$STRANA)
  zbyvajici_strany <- setdiff(vsechny_strany, poradi_stran)
  finalne_poradi <- c(poradi_stran, zbyvajici_strany)

  pivot_df <- pivot_df %>%
    mutate(STRANA = factor(STRANA, levels = finalne_poradi)) %>%
    arrange(STRANA) %>%
    mutate(STRANA = as.character(STRANA))

  if (rok_val %in% c(2013, 2017)) {
    pivot_df <- pivot_df %>%
      select(
        Strana = STRANA,
        `2 skrutinia (simulace)` = `2skrut`,
        `D'Hondt (simulace)` = `dhondt`,
        `2 skrutinia (přepočet)` = `real_2skrut`,
        `D'Hondt (realita)` = `real_dhondt`
      )
  } else {
    pivot_df <- pivot_df %>%
      select(
        Strana = STRANA,
        `2 skrutinia (simulace)` = `2skrut`,
        `D'Hondt (simulace)` = `dhondt`,
        `2 skrutinia (realita)` = `real_2skrut`,
        `D'Hondt (přepočet)` = `real_dhondt`
      )
  }

  return(pivot_df)
}

tabulka_13_df <- vytvor_projekci_roku(2013)
tabulka_14_df <- vytvor_projekci_roku(2017)
tabulka_15_df <- vytvor_projekci_roku(2021)
tabulka_16_df <- vytvor_projekci_roku(2025)


# ==============================================================================
# VO5: Jaký vliv má přechod na algoritmicky optimalizovanou mapu na fenomén prostorové
#      nerovnosti a odčerpávání mandátů z regionů, který generuje současný volební systém?
# ==============================================================================
cat("Generuji data pro VO5...\n")

# --- Tabulka 17: Počet a podíl mandátů rozdělovaných ve druhém skrutiniu na celostátní úrovni ---
skrutinium_souhrn <- reg_vse %>%
  filter(str_detect(metoda, "2skrut")) %>%
  group_by(rok, metoda, sim_id) %>%
  summarise(
    celkem_m1 = sum(m1, na.rm = TRUE),
    celkem_m2 = sum(m2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(rok, metoda) %>%
  summarise(
    prumerny_pocet_m2 = mean(celkem_m2),
    min_m2 = min(celkem_m2),
    max_m2 = max(celkem_m2),
    procento_z_celku = (prumerny_pocet_m2 / 200) * 100,
    .groups = "drop"
  )

tabulka_17_df <- skrutinium_souhrn %>%
  mutate(Metoda = mapuj_metodu(metoda, rok)) %>%
  arrange(rok, Metoda) %>%
  mutate(
    `% z celku` = sprintf("%.2f %%", procento_z_celku)
  ) %>%
  mutate(
    `% z celku` = gsub("\\.", ",", `% z celku`)
  ) %>%
  select(
    Rok = rok,
    Metoda,
    Průměr = prumerny_pocet_m2,
    Min = min_m2,
    Max = max_m2,
    `% z celku`
  )


# ==============================================================================
# HODNOCENÍ VYBRANÝCH MAPOVÝCH SIMULACÍ
# ==============================================================================
cat("Generuji data pro hodnocení map...\n")

# --- Tabulka 18: Úspěšnost generování geograficky validních a unikátních modelů volebních krajů (2013–2025) ---
meta_simulace <- gallagher_vysledky %>%
  group_by(rok, metoda) %>%
  summarise(
    pocet_simulaci = n(),
    pocet_nuts_ok = sum(map_nuts_ok == TRUE, na.rm = TRUE),
    .groups = "drop"
  )

tabulka_18_data <- list()
for (r in roky) {
  dir_png <- paste0(r, "/png_maps_merged_id_", r)
  pocet_unik <- if (dir.exists(dir_png)) {
    length(list.files(dir_png, pattern = "^mapa_.*\\.png$"))
  } else {
    NA
  }

  valid_sims <- meta_simulace %>%
    filter(rok == r, metoda == "dhondt") %>%
    pull(pocet_nuts_ok)

  total_sims <- meta_simulace %>%
    filter(rok == r, metoda == "dhondt") %>%
    pull(pocet_simulaci)

  tabulka_18_data[[as.character(r)]] <- data.frame(
    Rok = r,
    Simulace = total_sims,
    Validní = valid_sims,
    `Validní v %` = (valid_sims / total_sims) * 100,
    Unikátní = pocet_unik,
    check.names = FALSE
  )
}
tabulka_18_df <- bind_rows(tabulka_18_data) %>%
  mutate(
    `Validní v %` = sprintf("%.2f %%", `Validní v %`)
  ) %>%
  mutate(
    `Validní v %` = gsub("\\.", ",", `Validní v %`)
  )

cat("Výpočty pro všechny výzkumné otázky a sekce jsou dokončeny.\n\n")


# ==============================================================================
# 9. EXPORT VŠECH TABULEK DO WORDU
# ==============================================================================
cat("--- EXPORT TABULEK DO WORDU ---\n")

if (!requireNamespace("flextable", quietly = TRUE)) install.packages("flextable")
if (!requireNamespace("officer", quietly = TRUE)) install.packages("officer")
suppressPackageStartupMessages(library(flextable))
suppressPackageStartupMessages(library(officer))

tabulky_k_exportu <- list(
  "tabulka_5_odchylky_real_kraje" = tabulka_5_df,
  "tabulka_6_prostorova_spravedlnost" = tabulka_6_df,
  "tabulka_7_index_mal_souhrn" = tabulka_7_df,
  "tabulka_8_komplexni_stabilita_modelu" = tabulka_8_df,
  "tabulka_9_vyskyt_paradoxu_detail_strany" = tabulka_9_df,
  "tabulka_10_efektivni_prah_lijphart" = tabulka_10_df,
  "tabulka_11_gallagheruv_index" = tabulka_11_df,
  "tabulka_12_efektivni_pocet_stran_enp" = tabulka_12_df,
  "tabulka_13_projekce_2013" = tabulka_13_df,
  "tabulka_14_projekce_2017" = tabulka_14_df,
  "tabulka_15_projekce_2021" = tabulka_15_df,
  "tabulka_16_projekce_2025" = tabulka_16_df,
  "tabulka_17_skrutinium_souhrn" = tabulka_17_df,
  "tabulka_18_validita_simulaci" = tabulka_18_df
)

if (dir.exists("Word_Tabulky")) {
  unlink("Word_Tabulky", recursive = TRUE)
}
dir.create("Word_Tabulky")

for (nazev in names(tabulky_k_exportu)) {
  df <- tabulky_k_exportu[[nazev]]
  if (is.null(df) || nrow(df) == 0) next

  df_clean <- df
  # Převod sloupců typu 'Rok', 'Výchozí rok', 'Cílový rok' na text
  for (col in colnames(df_clean)) {
    if (col %in% c("Rok", "rok", "Výchozí rok", "Cílový rok")) {
      df_clean[[col]] <- as.character(df_clean[[col]])
    }
  }

  ft <- flextable(df_clean)
  ft <- theme_booktabs(ft)
  ft <- bold(ft, part = "header")
  ft <- bg(ft, bg = "#F5F5F5", part = "header")
  ft <- align(ft, align = "center", part = "all")
  ft <- fontsize(ft, size = 10, part = "all")
  ft <- padding(ft, padding = 4, part = "all")

  ft <- colformat_int(ft, big.mark = "")
  ft <- colformat_double(ft, digits = 2, big.mark = "", decimal.mark = ",")

  ft <- autofit(ft)

  heading_tabulky <- case_when(
    nazev == "tabulka_5_odchylky_real_kraje" ~ "Tabulka 5: Demografický vývoj a odchylky počtu registrovaných voličů ve 14 reálných krajích ČR od teoretického populačního ideálu",
    nazev == "tabulka_6_prostorova_spravedlnost" ~ "Tabulka 6: Velikostní rozdíly mezi volebními obvody v simulovaných a reálných modelech",
    nazev == "tabulka_7_index_mal_souhrn" ~ "Tabulka 7: Srovnání prostorového malapportionmentu (MAL indexu) a počtu chybně alokovaných mandátů v reálných a simulovaných modelech",
    nazev == "tabulka_8_komplexni_stabilita_modelu" ~ "Tabulka 8: Dlouhodobá stabilita simulovaných volebních obvodů v závislosti na zvolené odchylkové toleranci",
    nazev == "tabulka_9_vyskyt_paradoxu_detail_strany" ~ "Tabulka 9: Frekvence poškození jednotlivých politických stran paradoxem porušení logické sekvence",
    nazev == "tabulka_10_efektivni_prah_lijphart" ~ "Tabulka 10: Srovnání efektivního volebního prahu v krajích (v %) v simulovaném a reálném modelu v letech 2013–2025",
    nazev == "tabulka_11_gallagheruv_index" ~ "Tabulka 11: Analýza disproporcionality volebního systému pomocí Gallagherova indexu (LSq)",
    nazev == "tabulka_12_efektivni_pocet_stran_enp" ~ "Tabulka 12: Efektivní (ENP) a reálný počet politických stran zastoupených v Poslanecké sněmovně (2013–2025)",
    nazev == "tabulka_13_projekce_2013" ~ "Tabulka 13: Mandátová projekce na volby 2013",
    nazev == "tabulka_14_projekce_2017" ~ "Tabulka 14: Mandátová projekce na volby 2017",
    nazev == "tabulka_15_projekce_2021" ~ "Tabulka 15: Mandátová projekce na volby 2021",
    nazev == "tabulka_16_projekce_2025" ~ "Tabulka 16: Mandátová projekce na volby 2025",
    nazev == "tabulka_17_skrutinium_souhrn" ~ "Tabulka 17: Počet a podíl mandátů rozdělovaných ve druhém skrutiniu na celostátní úrovni",
    nazev == "tabulka_18_validita_simulaci" ~ "Tabulka 18: Úspěšnost generování geograficky validních a unikátních modelů volebních krajů (2013–2025)",
    TRUE ~ nazev
  )

  doc <- read_docx()
  doc <- body_add_par(doc, heading_tabulky, style = "heading 1")
  doc <- body_add_flextable(doc, value = ft)
  doc <- body_end_section_landscape(doc)

  cesta_uloz <- file.path("Word_Tabulky", paste0(nazev, ".docx"))
  print(doc, target = cesta_uloz)
}

cat("Všechny tabulky byly úspěšně exportovány do složky 'Word_Tabulky' (na šířku).\n\n")
cat("Hromadná analýza úspěšně dokončena.\n")
