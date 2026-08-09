################################################################################
# REDISTRICTING VOLBY 2021 - D'HONDT (DO 2021) VS. 2 SKRUTINIA (REFORMA 2021)
################################################################################

# 1. NASTAVENÍ PRACOVNÍ SLOŽKY A KNIHOVEN
library(here)
setwd(here("2021"))
library(sf)
library(tidyverse)
library(redist)
library(ggplot2)

# 2. POMOCNÉ FUNKCE
# ------------------------------------------------------------------------------

prideli_mandaty_regionum <- function(data_reg, rmc) {
    df <- data_reg %>%
        mutate(
            m_zaklad = floor(hlasy / rmc),
            zbytek_v = hlasy %% rmc
        )
    zbyva_m <- 200 - sum(df$m_zaklad)
    if (!is.na(zbyva_m) && zbyva_m > 0) {
        df <- df %>% arrange(desc(zbytek_v))
        limit <- min(zbyva_m, nrow(df))
        df$m_zaklad[1:limit] <- df$m_zaklad[1:limit] + 1
    }
    return(df %>% select(novy_region, mandaty_kraj = m_zaklad))
}

vypocitej_skrutinium_dhondt <- function(vysledky_reg, mandaty_reg) {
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
                mutate(quotient = pocet_hlasu / divisor) %>%
                arrange(desc(quotient)) %>%
                slice(1:n_m) %>%
                count(STRANA, name = "celkem_reg")
            .x %>%
                left_join(podily, by = "STRANA") %>%
                mutate(celkem_reg = replace_na(celkem_reg, 0))
        }) %>%
        ungroup()
}

vypocitej_skrutinium_2skrut <- function(vysledky_reg, mandaty_reg) {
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

    vstupy_2s <- skr1 %>%
        mutate(h_do_2s = ifelse(m1 == 0, pocet_hlasu, zbytek_h)) %>%
        group_by(STRANA) %>%
        summarise(h_zb_total = sum(h_do_2s, na.rm = TRUE), .groups = "drop")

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
            arrange(desc(zbytek_rvc), desc(h_zb_total), desc(los))
        vystup_2s$m2_total[1:doplnit] <- vystup_2s$m2_total[1:doplnit] + 1
    } else if (aktualni_m2 > mandaty_do_2s) {
        odebrat <- aktualni_m2 - mandaty_do_2s
        vystup_2s <- vystup_2s %>%
            mutate(los = runif(n())) %>%
            arrange(zbytek_rvc, h_zb_total, los)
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

# 3. PŘÍPRAVA MAPOVÁNÍ ORP
# ------------------------------------------------------------------------------
orp_mapping <- read.csv("ORP OBEC.csv")
volici_raw <- read.csv("volici 2021.csv")

statutarni_mesta <- data.frame(
    OKRES = c(1100, 3203, 4207, 5103, 5302, 6202, 8105, 8106),
    ORP = c(1000, 3209, 4214, 5105, 5309, 6203, 8117, 8119),
    JMENO.ORP = c("Praha", "Plzeň", "Ústí nad Labem", "Liberec", "Pardubice", "Brno", "Opava", "Ostrava")
)

chybejici_kody <- volici_raw %>%
    distinct(OKRES, OBEC) %>%
    filter(!(OBEC %in% orp_mapping$KOD.OBCE)) %>%
    inner_join(statutarni_mesta, by = "OKRES") %>%
    mutate(KOD.OBCE = OBEC, JMENO.OBCE = paste(JMENO.ORP, "- část")) %>%
    select(ORP, JMENO.ORP, KOD.OBCE, JMENO.OBCE)

orp_mapping_fixed <- orp_mapping %>%
    bind_rows(chybejici_kody) %>%
    # Přidání zahraničních hlasů (2021) do ORP Ústí nad Labem (4214) - Ústecký kraj
    bind_rows(data.frame(ORP = 4214, JMENO.ORP = "Ústí nad Labem", KOD.OBCE = 999997, JMENO.OBCE = "Zahraničí"))

seat_mapping <- orp_mapping_fixed %>%
    mutate(
        m_orp = str_to_lower(str_trim(JMENO.ORP)),
        m_obec = str_to_lower(str_trim(JMENO.OBCE))
    ) %>%
    filter(m_orp == m_obec | (JMENO.ORP == "Praha" & KOD.OBCE == 554782)) %>%
    group_by(ORP) %>%
    summarise(SEAT_KOD = first(KOD.OBCE), .groups = "drop")

# 4. VOLEBNÍ DATA A PŘÍPRAVA POPULACÍ
# ------------------------------------------------------------------------------
vysledky_raw <- read.csv("VOLBY 2021.csv")
klic_stran <- read.csv("klic_stran_2021.csv")

volici_obec <- volici_raw %>%
    filter(TYP_FORM == 1) %>%
    group_by(OBEC) %>%
    summarise(VOL_SEZNAM = sum(VOL_SEZNAM, na.rm = TRUE), .groups = "drop")

vysledky_orp_ready <- vysledky_raw %>%
    filter(TYP_FORM == 2) %>%
    left_join(orp_mapping_fixed, by = c("OBEC" = "KOD.OBCE")) %>%
    filter(!is.na(ORP)) %>%
    group_by(ORP, KSTRANA) %>%
    summarise(HLASY_ORP = sum(POC_HLASU, na.rm = TRUE), .groups = "drop") %>%
    left_join(klic_stran, by = "KSTRANA") %>%
    rename(STRANA = ZKRATKA)

volici_orp <- orp_mapping_fixed %>%
    left_join(volici_obec, by = c("KOD.OBCE" = "OBEC")) %>%
    group_by(ORP) %>%
    summarise(
        pop_redist = sum(VOL_SEZNAM[KOD.OBCE != 999997], na.rm = TRUE),
        JMENO.ORP = first(JMENO.ORP),
        .groups = "drop"
    ) %>%
    left_join(
        vysledky_orp_ready %>% group_by(ORP) %>% summarise(pop_mandaty = sum(HLASY_ORP, na.rm = TRUE), .groups = "drop"),
        by = "ORP"
    ) %>%
    mutate(ORP_ID = ORP) %>%
    left_join(seat_mapping, by = "ORP")

celkem_hlasu_cr <- sum(volici_orp$pop_mandaty, na.rm = TRUE)
rmc_celostatni <- round(celkem_hlasu_cr / 200)

soucty_hlasu <- vysledky_orp_ready %>%
    group_by(STRANA) %>%
    summarise(hlasy_celkem = sum(HLASY_ORP), .groups = "drop") %>%
    mutate(procenta_hlasu = hlasy_celkem / sum(hlasy_celkem) * 100)

postupujici <- soucty_hlasu %>%
    filter((STRANA == "SPOLU" & procenta_hlasu >= 11) |
        (STRANA == "Pirāti+STAN" & procenta_hlasu >= 8) |
        (!(STRANA %in% c("SPOLU", "Pirāti+STAN")) & procenta_hlasu >= 5)) %>%
    pull(STRANA)

# 5. GEOMETRIE
# ------------------------------------------------------------------------------
mapa_orp_raw <- st_read("ORP_P.shp", quiet = TRUE)

kod_praha_mapa <- as.numeric(mapa_orp_raw$SPR_OB_KOD[grep("Praha", mapa_orp_raw$NAZEV)])[1]
cat("Zjištěný kód Prahy v mapě (SPR_OB_KOD):", kod_praha_mapa, "\n")

mapa_orp <- mapa_orp_raw %>%
    st_make_valid() %>%
    mutate(JOIN_ID = as.numeric(SPR_OB_KOD)) %>%
    left_join(
        volici_orp %>% mutate(SEAT_KOD = ifelse(ORP == 1000, kod_praha_mapa, SEAT_KOD)),
        by = c("JOIN_ID" = "SEAT_KOD")
    ) %>%
    filter(!is.na(pop_redist))

if (nrow(mapa_orp) != 206) {
    chybejici <- setdiff(volici_orp$JMENO.ORP, mapa_orp$JMENO.ORP)
    warning("Pozor, mapa po joinu nemá 206 jednotek (aktuálně: ", nrow(mapa_orp), ")! Chybí: ", paste(chybejici, collapse = ", "))
}

mapa_zbytek <- mapa_orp %>% filter(ORP_ID != 1000)
mapa_praha <- mapa_orp %>% filter(ORP_ID == 1000)

mapa_kraje <- st_read("Kraje.shp", quiet = TRUE) %>%
    st_make_valid() %>%
    st_transform(st_crs(mapa_orp))

mapa_nuts2 <- st_read("nuts2.shp", quiet = TRUE) %>%
    st_make_valid() %>%
    st_transform(st_crs(mapa_orp))

mapa_zbytek <- st_join(mapa_zbytek, mapa_kraje %>% select(KRAJ_KOD = kod), join = st_intersects, largest = TRUE)
mapa_zbytek <- st_join(mapa_zbytek, mapa_nuts2 %>% select(NUTS2_KOD = 1), join = st_intersects, largest = TRUE)
mapa_praha$KRAJ_KOD <- as.numeric(NA)
mapa_praha$NUTS2_KOD <- "CZ01"

# 6. SIMULAČNÍ SMYČKA (SAMPLING)
# ------------------------------------------------------------------------------
if (dir.exists("png_maps_merged_id_2021")) unlink("png_maps_merged_id_2021", recursive = TRUE)
dir.create("png_maps_merged_id_2021")

vysledky_dhondt_vse <- list()
vysledky_2skrut_vse <- list()
regionalni_dhondt_vse <- list()
regionalni_2skrut_vse <- list()

mapa_zbytek <- mapa_zbytek %>% arrange(ORP_ID)
mapa_redist <- redist_map(mapa_zbytek, total_pop = pop_redist, ndists = 8, pop_tol = 0.05, counties = KRAJ_KOD)

constraints <- redist_constr(mapa_redist) %>%
    add_constr_splits(strength = 4.0, admin = NUTS2_KOD) %>%
    add_constr_edges_rem(strength = 0.5)

n_iters <- 5000
cat("Generuji ", n_iters, " plánů hraničních map pomocí SMC...\n")
set.seed(2021)

plany_smc <- redist_smc(mapa_redist,
    nsims = n_iters,
    compactness = 1.0,
    counties = KRAJ_KOD,
    constraints = constraints,
    silent = FALSE,
    ncores = 1
)

# PŘÍPRAVA DAT PRO ANALÝZU STABILITY POPULACÍ
nacti_pop_pro_rok <- function(r) {
    path <- file.path("..", r, paste0("volici ", r, ".csv"))
    if (!file.exists(path)) {
        return(NULL)
    }
    read.csv(path) %>%
        group_by(OBEC) %>%
        summarise(pop = sum(VOL_SEZNAM, na.rm = TRUE), .groups = "drop") %>%
        left_join(orp_mapping_fixed, by = c("OBEC" = "KOD.OBCE")) %>%
        filter(!is.na(ORP)) %>%
        group_by(ORP) %>%
        summarise(pop_redist = sum(pop, na.rm = TRUE), .groups = "drop") %>%
        mutate(rok = r)
}
pop_2025 <- nacti_pop_pro_rok(2025)
pop_2021_ref <- volici_orp %>%
    select(ORP, pop_redist) %>%
    mutate(rok = 2021)

vysledky_stability_vse <- list()
# ------------------------------------------------------------------------------

matice_smc_vse <- get_plans_matrix(plany_smc)

unique_indices <- which(!duplicated(t(matice_smc_vse)))

for (i in 1:n_iters) {
    mapa_zbytek$novy_region <- matice_smc_vse[, i]
    mapa_praha$novy_region <- 9
    orp_reg_map <- bind_rows(
        mapa_zbytek %>% st_drop_geometry() %>% select(ORP_ID, novy_region, pop_redist, pop_mandaty, NUTS2_KOD),
        mapa_praha %>% st_drop_geometry() %>% select(ORP_ID, novy_region, pop_redist, pop_mandaty) %>% mutate(NUTS2_KOD = "CZ01")
    )

    nuts_overlap <- orp_reg_map %>%
        group_by(novy_region) %>%
        summarise(pocet_nuts2 = n_distinct(NUTS2_KOD))
    limit_porusen <- any(nuts_overlap$pocet_nuts2 > 2)

    pop_regiony <- orp_reg_map %>%
        group_by(novy_region) %>%
        summarise(hlasy = sum(pop_mandaty, na.rm = TRUE), .groups = "drop")
    mandaty_regionum <- prideli_mandaty_regionum(pop_regiony, rmc_celostatni)

    vysledky_loop <- vysledky_orp_ready %>%
        filter(STRANA %in% postupujici) %>%
        left_join(orp_reg_map %>% select(ORP_ID, novy_region), by = c("ORP" = "ORP_ID")) %>%
        group_by(novy_region, STRANA) %>%
        summarise(pocet_hlasu = sum(HLASY_ORP), .groups = "drop") %>%
        group_by(novy_region) %>%
        mutate(procenta_v_regionu = pocet_hlasu / sum(pocet_hlasu) * 100) %>%
        ungroup()

    # D'Hondt
    res_dh <- vypocitej_skrutinium_dhondt(vysledky_loop, mandaty_regionum)
    vysledky_dhondt_vse[[i]] <- res_dh %>%
        group_by(STRANA) %>%
        summarise(celkem = sum(celkem_reg), .groups = "drop") %>%
        mutate(sim_id = i, map_nuts_ok = !limit_porusen)
    regionalni_dhondt_vse[[i]] <- res_dh %>% mutate(sim_id = i, map_nuts_ok = !limit_porusen)

    # 2 SKRUTINIA
    res_2s <- vypocitej_skrutinium_2skrut(vysledky_loop, mandaty_regionum)
    vysledky_2skrut_vse[[i]] <- res_2s %>%
        group_by(STRANA) %>%
        summarise(celkem = sum(celkem_reg), .groups = "drop") %>%
        mutate(sim_id = i, map_nuts_ok = !limit_porusen)
    regionalni_2skrut_vse[[i]] <- res_2s %>% mutate(sim_id = i, map_nuts_ok = !limit_porusen)

    # STABILITA OBVODŮ
    vypocitej_odchylku <- function(pop_data, mapping) {
        if (is.null(pop_data)) {
            return(as.numeric(NA))
        }
        reg_pops <- mapping %>%
            left_join(pop_data, by = c("ORP_ID" = "ORP")) %>%
            group_by(novy_region) %>%
            summarise(p = sum(pop_redist.y, na.rm = TRUE), .groups = "drop")
        ideal <- sum(reg_pops$p) / 9
        return(max(abs(reg_pops$p - ideal) / ideal)) # Maximální odchylka
    }

    vysledky_stability_vse[[i]] <- data.frame(
        sim_id = i,
        map_nuts_ok = !limit_porusen,
        dev_2021 = vypocitej_odchylku(pop_2021_ref, orp_reg_map),
        dev_2025 = vypocitej_odchylku(pop_2025, orp_reg_map)
    )

    if (i %in% unique_indices && !limit_porusen) {
        mapa_plot <- ggplot() +
            geom_sf(data = bind_rows(mapa_zbytek, mapa_praha), aes(fill = as.factor(novy_region)), color = "white", lwd = 0.1) +
            geom_sf(data = mapa_kraje, fill = NA, color = "black", lwd = 0.4, alpha = 0.4) +
            geom_sf(data = mapa_nuts2, fill = NA, color = "black", lwd = 0.8, alpha = 0.7) +
            scale_fill_brewer(palette = "Set3", name = "Region") +
            theme_void() +
            labs(title = paste("Model 9 regionů 2021 - Iterace", i))
        ggsave(filename = paste0("png_maps_merged_id_2021/mapa_", i, ".png"), plot = mapa_plot, width = 8, height = 6, bg = "white")
    }
    if (i %% 100 == 0) cat("Dokončeno:", i, "/", n_iters, "\n")
}

# 7. ANALÝZA A EXPORT
# ------------------------------------------------------------------------------
vysledky_final_dh <- bind_rows(vysledky_dhondt_vse)
vysledky_final_2s <- bind_rows(vysledky_2skrut_vse)
regionalni_final_dh <- bind_rows(regionalni_dhondt_vse)
regionalni_final_2s <- bind_rows(regionalni_2skrut_vse)

if (!dir.exists("csv_merged_id")) dir.create("csv_merged_id")

# 1. Celostátní hlasy stran
write.csv(soucty_hlasu, "csv_merged_id/soucty_hlasu_2021.csv", row.names = FALSE)

# 2. Celostátní mandáty ze všech 5000 simulací
write.csv(vysledky_final_dh, "csv_merged_id/simulace_mandaty_dhondt_2021.csv", row.names = FALSE)
write.csv(vysledky_final_2s, "csv_merged_id/simulace_mandaty_2skrut_2021.csv", row.names = FALSE)

# 3. Regionální mandáty a hlasy ze všech 5000 simulací
write.csv(regionalni_final_dh, "csv_merged_id/simulace_regionalni_dhondt_2021.csv", row.names = FALSE)
write.csv(regionalni_final_2s, "csv_merged_id/simulace_regionalni_2skrut_2021.csv", row.names = FALSE)

# 5. Stabilita
write.csv(bind_rows(vysledky_stability_vse), "csv_merged_id/simulace_stabilita_2021.csv", row.names = FALSE)

cat("\n--- HOTOVO. Detailní data pro rok 2021 uložena do csv_merged_id/ ---\n")
