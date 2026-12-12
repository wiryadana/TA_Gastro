---
  title: "ANALISIS SENSITIVITAS EKSPLORATIF: AFP KONTINU, ROC, UP7-ALBI, DAN REGRESI LOGISTIK"
subtitle: "Perbandingan Lintas Kohort S1 (n = 73), S3b (n = 72), dan S6b (n = 68)"
date: now
date-format: "DD MMMM YYYY, HH:mm"
author: "Kadek Adit Wiryadana"
format:
  html:
  embed-resources: true
theme: flatly
toc: true
toc-depth: 3
code-fold: true
page-layout: full
docx:
  echo: false
warning: false
message: false
lang: id
---
  
```{r}
#| label: setup-data-cohorts
#| include: false
#| warning: false
#| message: false

library(googlesheets4)
library(dplyr)
library(tidyr)
library(stringr)
library(knitr)
library(pROC)
library(ggplot2)

TARGET_N     <- 68
SHEET_TARGET <- "MAIN_60"
URL_SHEET    <- "[https://docs.google.com/spreadsheets/d/1A6WNMCTLlWBLoow7D_ak3Yjy1DNDGgSv26aveFiQTJY/edit?gid=0#gid=0](https://docs.google.com/spreadsheets/d/1A6WNMCTLlWBLoow7D_ak3Yjy1DNDGgSv26aveFiQTJY/edit?gid=0#gid=0)"

# ==============================================================================
# 1. FUNGSI BANTU
# ==============================================================================
to_chr <- function(x) {
  if (is.list(x)) {
    vapply(x, function(el) if (length(el) == 0 || is.null(el)) NA_character_ else as.character(el[1]), character(1))
  } else {
    as.character(x)
  }
}

to_num <- function(x) {
  s <- trimws(to_chr(x))
  s[s %in% c("", "-", "NA", "N/A", "Tidak ada", "NULL")] <- NA_character_
  s <- gsub("^[<>]=?\\s*", "", s)
  s <- ifelse(grepl(",", s) & grepl("\\.", s), gsub(",", "", s), gsub(",", ".", s))
  suppressWarnings(as.numeric(s))
}

to_date_safe <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  s <- trimws(to_chr(x))
  s[s %in% c("", "-", "NA", "Tidak ada")] <- NA_character_
  d <- suppressWarnings(as.Date(s))
  miss <- is.na(d) & !is.na(s)
  if (any(miss)) d[miss] <- suppressWarnings(as.Date(s[miss], format = "%d/%m/%Y"))
  d
}

fmt_num <- function(x, digits = 2) {
  vapply(x, function(v) {
    if (is.na(v) || is.nan(v) || is.infinite(v)) return("-")
    trimws(formatC(round(v, digits), format = "f", digits = digits, decimal.mark = ",", big.mark = "."))
  }, character(1))
}

fmt_p <- function(p, digits = 4) {
  vapply(p, function(v) {
    if (is.na(v) || is.nan(v)) return("-")
    if (v < 0.0001) return("<0,0001")
    trimws(formatC(round(v, digits), format = "f", digits = digits, decimal.mark = ","))
  }, character(1))
}

biv_2x2 <- function(dat, col) {
  d_sub <- dat %>% select(x = all_of(col), y = Respon_Bin) %>% filter(!is.na(x), !is.na(y))
  lvls  <- levels(d_sub$x)
  if (nrow(d_sub) < 5 || length(lvls) != 2) {
    return(list(n_uji = "-", n_ref = "-", rr = NA_real_, lo = NA_real_, hi = NA_real_, p = NA_real_, metode = "-"))
  }
  a <- sum(d_sub$x == lvls[2] & d_sub$y == 1)
  b <- sum(d_sub$x == lvls[2] & d_sub$y == 0)
  c <- sum(d_sub$x == lvls[1] & d_sub$y == 1)
  d <- sum(d_sub$x == lvls[1] & d_sub$y == 0)
  if ((a + b) == 0 || (c + d) == 0) {
    return(list(n_uji = "-", n_ref = "-", rr = NA_real_, lo = NA_real_, hi = NA_real_, p = NA_real_, metode = "-"))
  }
  mat <- matrix(c(a, b, c, d), nrow = 2, byrow = TRUE)
  chi <- suppressWarnings(chisq.test(mat, correct = FALSE))
  if (any(chi$expected < 5)) {
    p_v <- fisher.test(mat)$p.value
    met <- "Fisher Exact"
  } else {
    p_v <- chi$p.value
    met <- "Chi-square"
  }
  ac <- ifelse(any(c(a, b, c, d) == 0), a + 0.5, a)
  bc <- ifelse(any(c(a, b, c, d) == 0), b + 0.5, b)
  cc <- ifelse(any(c(a, b, c, d) == 0), c + 0.5, c)
  dc <- ifelse(any(c(a, b, c, d) == 0), d + 0.5, d)
  rr <- (ac / (ac + bc)) / (cc / (cc + dc))
  se <- sqrt((1 / ac) - (1 / (ac + bc)) + (1 / cc) - (1 / (cc + dc)))
  lo <- exp(log(rr) - 1.96 * se)
  hi <- exp(log(rr) + 1.96 * se)
  
  list(
    n_uji  = paste0(a, "/", a + b, " (", fmt_num(100 * a / (a + b), 1), "%)"),
    n_ref  = paste0(c, "/", c + d, " (", fmt_num(100 * c / (c + d), 1), "%)"),
    rr     = rr, lo = lo, hi = hi, p = p_v, metode = met,
    rr_ci  = paste0(fmt_num(rr, 2), " (", fmt_num(lo, 2), "–", fmt_num(hi, 2), ")"),
    p_str  = paste0(fmt_p(p_v, 4), ifelse(p_v < 0.05, " *", ""))
  )
}

# ==============================================================================
# 2. TARIK DATA GOOGLE SHEETS & BENTUK 3 KOHORT (S1, S3b, S6b)
# ==============================================================================
gs4_auth(email = TRUE)

raw_main <- read_sheet(ss = URL_SHEET, sheet = SHEET_TARGET, range = "A:AF", col_types = "c")
raw_cr   <- read_sheet(ss = URL_SHEET, sheet = SHEET_TARGET,
                       range = paste0("AO1:AO", nrow(raw_main) + 1), col_types = "c")

if (nrow(raw_cr) < nrow(raw_main)) {
  raw_cr <- bind_rows(
    raw_cr,
    tibble(Creatinin_pretreatment = rep(NA_character_, nrow(raw_main) - nrow(raw_cr)))
  )
}

data_all <- bind_cols(raw_main, raw_cr) %>%
  filter(!is.na(RM) & trimws(RM) != "") %>%
  mutate(
    Usia_Num          = to_num(USIA_DIAGNOSIS),
    ECOG_Num          = to_num(ECOG_SKOR),
    CTP_Skor_Num      = to_num(CTP_SKOR_ANGKA),
    AFP_ng_Num        = to_num(AFP_NG_ML),
    Albumin_gdL       = to_num(ALBUMIN_G_DL),
    Bilirubin_mgdL    = to_num(BILIRUBIN_TOTAL_MG_DL),
    Limfosit_Num      = to_num(LIMFOSIT_TOTAL_MM3),
    BB_kg             = to_num(BERAT_BADAN_KG),
    Total_Dosis_12m   = to_num(TOTAL_DOSIS_TERIMA_12MG),
    Jumlah_Nodul      = to_num(JUMLAH_NODUL),
    Ukuran_Maks_cm    = to_num(UKURAN_NODUL_TERBESAR_CM),
    Creatinin_Num     = to_num(Creatinin_pretreatment),
    ALBI_Sheet        = to_num(SKOR_ALBI),
    PNI_Sheet         = to_num(SKOR_PNI),
    RDI_Sheet         = to_num(RDI_PERSEN),
    Tgl_Mulai         = to_date_safe(TGL_MULAI_TERAPI),
    
    Riwayat_Tx_Raw = trimws(coalesce(RIWAYAT_TERAPI_SEBELUMNYA, "")),
    Is_No_Lenva    = grepl("eksklusi|belum.*lenva|tidak.*lenva|bukan lenva",
                           paste(coalesce(TGL_MULAI_TERAPI, ""), coalesce(MRECIST_HASIL, ""), Riwayat_Tx_Raw),
                           ignore.case = TRUE),
    Is_Transplant  = grepl("transplant", Riwayat_Tx_Raw, ignore.case = TRUE),
    Is_Prior_Tx    = (!Is_Transplant) & grepl("tace|reseksi|ablasi|rfa|sbrt|tare|operasi|peit",
                                              Riwayat_Tx_Raw, ignore.case = TRUE),
    
    Skor_ALBI_Calc = ifelse(!is.na(Bilirubin_mgdL) & Bilirubin_mgdL > 0 & !is.na(Albumin_gdL),
                            (0.66 * log10(Bilirubin_mgdL * 17.1)) - (0.085 * (Albumin_gdL * 10)),
                            NA_real_),
    Skor_ALBI      = coalesce(Skor_ALBI_Calc, ALBI_Sheet),
    ALBI_Kat       = factor(ifelse(Skor_ALBI <= -2.60, "ALBI 1", "ALBI 2–3"),
                            levels = c("ALBI 2–3", "ALBI 1")),
    
    CTP_Kelas_Clean = case_when(
      toupper(trimws(CTP_KELAS)) %in% c("A", "B", "C") ~ toupper(trimws(CTP_KELAS)),
      !is.na(CTP_Skor_Num) & CTP_Skor_Num <= 6  ~ "A",
      !is.na(CTP_Skor_Num) & CTP_Skor_Num <= 9  ~ "B",
      !is.na(CTP_Skor_Num) & CTP_Skor_Num >= 10 ~ "C",
      TRUE ~ NA_character_
    ),
    CTP_Kat = factor(ifelse(CTP_Kelas_Clean == "A", "CTP A", "CTP B–C"),
                     levels = c("CTP B–C", "CTP A")),
    
    BCLC_Detail = case_when(
      grepl("^0|^A", toupper(trimws(BCLC_STADIUM))) ~ "BCLC A",
      grepl("^B",    toupper(trimws(BCLC_STADIUM))) ~ "BCLC B",
      grepl("^C",    toupper(trimws(BCLC_STADIUM))) ~ "BCLC C",
      grepl("^D",    toupper(trimws(BCLC_STADIUM))) ~ "BCLC D",
      TRUE ~ NA_character_
    ),
    ECOG_Kat = factor(ifelse(ECOG_Num %in% c(0, 1), "ECOG 0–1", "ECOG ≥ 2"),
                      levels = c("ECOG ≥ 2", "ECOG 0–1")),
    
    Skor_PNI = coalesce(ifelse(!is.na(Albumin_gdL) & !is.na(Limfosit_Num),
                               (10 * Albumin_gdL) + (0.005 * Limfosit_Num), NA_real_),
                        PNI_Sheet),
    
    Skor_Up7 = ifelse(!is.na(Jumlah_Nodul) & !is.na(Ukuran_Maks_cm),
                      Jumlah_Nodul + Ukuran_Maks_cm, NA_real_),
    UpToSeven_Kat = factor(
      case_when(
        !is.na(Skor_Up7) & Skor_Up7 <= 7 ~ "Sesuai (≤ 7)",
        !is.na(Skor_Up7) & Skor_Up7 > 7  ~ "Tidak Sesuai (> 7)",
        grepl("within|sesuai|in", UP_TO_SEVEN_STATUS, ignore.case = TRUE) ~ "Sesuai (≤ 7)",
        grepl("beyond|out|tidak", UP_TO_SEVEN_STATUS, ignore.case = TRUE) ~ "Tidak Sesuai (> 7)",
        TRUE ~ NA_character_
      ),
      levels = c("Tidak Sesuai (> 7)", "Sesuai (≤ 7)")
    ),
    
    # Transformasi AFP & Kategori Uji
    AFP_log10 = ifelse(!is.na(AFP_ng_Num), log10(pmax(AFP_ng_Num, 0.1)), NA_real_),
    AFP_200   = factor(ifelse(AFP_ng_Num < 200, "AFP < 200", "AFP ≥ 200"),
                       levels = c("AFP ≥ 200", "AFP < 200")),
    AFP_400   = factor(ifelse(AFP_ng_Num < 400, "AFP < 400", "AFP ≥ 400"),
                       levels = c("AFP ≥ 400", "AFP < 400")),
    
    # Skor Komposit Up7-ALBI (Lu dkk., 2025): 0 = Rendah, 1 = Menengah, 2 = Tinggi
    Up7_ALBI_Skor = as.integer(UpToSeven_Kat == "Tidak Sesuai (> 7)") +
      as.integer(ALBI_Kat == "ALBI 2–3"),
    Up7_ALBI_Grp  = factor(
      case_when(
        Up7_ALBI_Skor == 0 ~ "Skor 0 (Up7 ≤7 & ALBI 1)",
        Up7_ALBI_Skor == 1 ~ "Skor 1 (Salah satu berisiko)",
        Up7_ALBI_Skor == 2 ~ "Skor 2 (Up7 >7 & ALBI 2–3)",
        TRUE ~ NA_character_
      ),
      levels = c("Skor 0 (Up7 ≤7 & ALBI 1)", "Skor 1 (Salah satu berisiko)", "Skor 2 (Up7 >7 & ALBI 2–3)")
    ),
    Up7_ALBI_Bin  = factor(
      ifelse(Up7_ALBI_Skor <= 1, "Up7-ALBI 0–1 (Rendah–Menengah)", "Up7-ALBI 2 (Tinggi)"),
      levels = c("Up7-ALBI 2 (Tinggi)", "Up7-ALBI 0–1 (Rendah–Menengah)")
    ),
    
    Dosis_Standar_BB = ifelse(BB_kg >= 60, 12, 8),
    RDI_12m = coalesce(
      ifelse(!is.na(Total_Dosis_12m) & !is.na(Dosis_Standar_BB),
             (Total_Dosis_12m / (Dosis_Standar_BB * 84)) * 100, NA_real_),
      RDI_Sheet
    ),
    
    mRECIST_Raw = trimws(coalesce(MRECIST_HASIL, "")),
    Respon_Bin  = ifelse(grepl("^(CR|PR|SD)$|complete|partial|stable", mRECIST_Raw, ignore.case = TRUE), 1L, 0L),
    
    Flag_Missing_Inti = is.na(Usia_Num) | is.na(Skor_ALBI) | is.na(AFP_ng_Num) | is.na(UpToSeven_Kat) |
      is.na(CTP_Kat) | is.na(ECOG_Kat) | is.na(Skor_PNI) | is.na(Creatinin_Num) |
      is.na(RDI_12m) | is.na(BCLC_Detail) | is.na(Tgl_Mulai),
    Flag_CTP_C        = CTP_Kelas_Clean == "C"
  )

# Basis 74
df_74 <- data_all %>%
  filter(!Is_No_Lenva, !is.na(Usia_Num) & Usia_Num >= 18, !Is_Transplant, !is.na(Skor_ALBI), !Is_Prior_Tx)

# Definisi 3 Kohort yang Diuji
cohorts <- list(
  "S1 (n=73)"  = df_74 %>% filter(!Flag_Missing_Inti),
  "S3b (n=72)" = df_74 %>% filter(!Flag_Missing_Inti, !Flag_CTP_C),
  "S6b (n=68)" = df_74 %>% filter(!Flag_Missing_Inti) %>%
    arrange(desc(Tgl_Mulai), desc(as.numeric(NO))) %>%
    slice_head(n = TARGET_N)
)
```

## 1. Analisis ROC AFP Pra-Terapi dan Perbandingan Titik Potong (200, 400, dan Youden)

Evaluasi dilakukan dengan memprediksi luaran **Penyakit Terkontrol (CR/PR/SD)** menggunakan kadar AFP lebih rendah (`direction = ">"` pada `pROC`, yakni kelompok progresif memiliki nilai AFP lebih tinggi).

```{r}
#| label: tbl-roc-afp
#| tbl-cap: "Performa Diskriminasi (ROC) dan Uji Mann–Whitney Kadar AFP Pra-Terapi Lintas Skenario"

roc_objs   <- list()
roc_df_all <- list()
roc_sum    <- list()
afp_cut_tbl <- list()

for (nm in names(cohorts)) {
  d <- cohorts[[nm]]
  r_obj <- roc(response = d$Respon_Bin, predictor = d$AFP_ng_Num,
               levels = c(0, 1), direction = ">", quiet = TRUE)
  roc_objs[[nm]] <- r_obj
  ci_v  <- as.numeric(ci.auc(r_obj, method = "delong"))
  best  <- coords(r_obj, x = "best", best.method = "youden",
                  ret = c("threshold", "sensitivity", "specificity"),
                  transpose = FALSE)[1, , drop = FALSE]
  mw_p  <- wilcox.test(AFP_ng_Num ~ Respon_Bin, data = d)$p.value
  
  med_ctrl <- median(d$AFP_ng_Num[d$Respon_Bin == 1], na.rm = TRUE)
  med_prog <- median(d$AFP_ng_Num[d$Respon_Bin == 0], na.rm = TRUE)
  
  roc_sum[[nm]] <- tibble(
    Skenario          = nm,
    `Median AFP Terkontrol` = fmt_num(med_ctrl, 2),
    `Median AFP Progresif`  = fmt_num(med_prog, 2),
    `p Mann–Whitney`  = paste0(fmt_p(mw_p, 4), ifelse(mw_p < 0.05, " *", "")),
    `AUC (IK 95%)`    = paste0(fmt_num(ci_v[2], 3), " (", fmt_num(ci_v[1], 3), "–", fmt_num(ci_v[3], 3), ")"),
    `Cutoff Youden (ng/mL)` = fmt_num(best$threshold, 2),
    `Sensitivitas (%)`      = fmt_num(100 * best$sensitivity, 1),
    `Spesifisitas (%)`      = fmt_num(100 * best$specificity, 1)
  )
  
  # Simpan koordinat untuk kurva ROC gabungan
  roc_df_all[[nm]] <- tibble(
    Skenario = paste0(nm, " | AUC = ", fmt_num(ci_v[2], 3)),
    FPR      = 1 - r_obj$specificities,
    TPR      = r_obj$sensitivities
  ) %>% arrange(FPR, TPR)
  
  # Bandingkan 3 cutoff: <200 (PPHI), <400 (REFLECT), <Youden
  d_tmp <- d %>%
    mutate(
      AFP_Youden = factor(ifelse(AFP_ng_Num < best$threshold, "Di bawah Youden", "Di atas/sama Youden"),
                          levels = c("Di atas/sama Youden", "Di bawah Youden"))
    )
  
  b200 <- biv_2x2(d_tmp, "AFP_200")
  b400 <- biv_2x2(d_tmp, "AFP_400")
  byou <- biv_2x2(d_tmp, "AFP_Youden")
  
  afp_cut_tbl[[nm]] <- tibble(
    Skenario     = nm,
    `Titik Potong AFP` = c("< 200 ng/mL (PPHI)", "< 400 ng/mL (REFLECT)",
                           paste0("< ", fmt_num(best$threshold, 1), " ng/mL (Youden)")),
    `Terkontrol (AFP Rendah)` = c(b200$n_uji, b400$n_uji, byou$n_uji),
    `Terkontrol (AFP Tinggi)` = c(b200$n_ref, b400$n_ref, byou$n_ref),
    `RR (IK 95%)`             = c(b200$rr_ci, b400$rr_ci, byou$rr_ci),
    `Nilai p`                 = c(b200$p_str, b400$p_str, byou$p_str),
    Metode                    = c(b200$metode, b400$metode, byou$metode)
  )
}

kable(bind_rows(roc_sum), format = "markdown")
```

```{r}
#| label: tbl-afp-cutoffs
#| tbl-cap: "Perbandingan Analisis Bivariat AFP Berdasarkan Tiga Titik Potong Lintas Skenario"

kable(bind_rows(afp_cut_tbl), format = "markdown")
```

```{r}
#| label: fig-roc-afp
#| fig-cap: "Kurva ROC Kadar AFP Pra-Terapi dalam Memprediksi Penyakit Terkontrol (mRECIST 12–16 Minggu) pada S1, S3b, dan S6b"
#| fig-width: 7
#| fig-height: 5

ggplot(bind_rows(roc_df_all), aes(x = FPR, y = TPR, color = Skenario)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey60") +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = c("#1f77b4", "#2ca02c", "#d62728")) +
  labs(
    x = "1 − Spesifisitas (False Positive Rate)",
    y = "Sensitivitas (True Positive Rate)",
    color = "Kohort & AUC"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", legend.direction = "vertical")
```

---
  
  ## 2. Stratifikasi Skor Komposit Up7-ALBI (Lu dkk., 2025)
  
  Skor komposit **Up7-ALBI** menggabungkan beban tumor (*beyond Up-to-Seven* $> 7$ = 1 poin) dan cadangan fungsi hati (ALBI Derajat 2–3 = 1 poin):
  * **Skor 0 (Risiko Rendah):** *Up-to-Seven* $\le 7$ **dan** ALBI Derajat 1.
* **Skor 1 (Risiko Menengah):** Salah satu kriteria berisiko (*Up-to-Seven* $> 7$ **atau** ALBI Derajat 2–3).
* **Skor 2 (Risiko Tinggi):** *Up-to-Seven* $> 7$ **dan** ALBI Derajat 2–3.

```{r}
#| label: tbl-up7-albi-gradasi
#| tbl-cap: "Distribusi Penyakit Terkontrol Menurut Gradasi Skor Up7-ALBI (0, 1, 2) dan Uji Tren Proporsi"

up7_grad_list <- list()
up7_bin_list  <- list()
up7_plot_df   <- list()

for (nm in names(cohorts)) {
  d <- cohorts[[nm]]
  
  agg <- d %>%
    group_by(Up7_ALBI_Skor, Up7_ALBI_Grp) %>%
    summarise(
      N = n(),
      Terkontrol = sum(Respon_Bin == 1),
      DCR = 100 * Terkontrol / N,
      .groups = "drop"
    ) %>%
    arrange(Up7_ALBI_Skor)
  
  # Uji tren Cochran-Armitage & Fisher 3x2
  p_trend <- if (nrow(agg) >= 2 && all(agg$N > 0)) {
    suppressWarnings(prop.trend.test(agg$Terkontrol, agg$N)$p.value)
  } else {
    NA_real_
  }
  mat_3x2 <- cbind(agg$Terkontrol, agg$N - agg$Terkontrol)
  p_fish3 <- if (nrow(mat_3x2) >= 2) fisher.test(mat_3x2)$p.value else NA_real_
  
  up7_grad_list[[nm]] <- agg %>%
    mutate(
      Skenario = nm,
      `Terkontrol / N (%)` = paste0(Terkontrol, "/", N, " (", fmt_num(DCR, 1), "%)"),
      `p Tren (Cochran–Armitage)` = ifelse(row_number() == 1,
                                           paste0(fmt_p(p_trend, 4), ifelse(!is.na(p_trend) & p_trend < 0.05, " *", "")), ""),
      `p Fisher (3×2)` = ifelse(row_number() == 1,
                                paste0(fmt_p(p_fish3, 4), ifelse(!is.na(p_fish3) & p_fish3 < 0.05, " *", "")), "")
    ) %>%
    select(Skenario, `Kategori Up7-ALBI` = Up7_ALBI_Grp, `Terkontrol / N (%)`,
           `p Tren (Cochran–Armitage)`, `p Fisher (3×2)`)
  
  up7_plot_df[[nm]] <- agg %>%
    mutate(Skenario = nm, Label_Skor = paste0("Skor ", Up7_ALBI_Skor))
  
  # Uji Bivariat 2x2: Up7-ALBI 0-1 vs 2
  b_up7a <- biv_2x2(d, "Up7_ALBI_Bin")
  up7_bin_list[[nm]] <- tibble(
    Skenario = nm,
    `Up7-ALBI 0–1 (Terkontrol)` = b_up7a$n_uji,
    `Up7-ALBI 2 (Terkontrol)`   = b_up7a$n_ref,
    `RR (IK 95%)`               = b_up7a$rr_ci,
    `Nilai p`                   = b_up7a$p_str,
    Metode                      = b_up7a$metode
  )
}

kable(bind_rows(up7_grad_list), format = "markdown")
```

```{r}
#| label: tbl-up7-albi-2x2
#| tbl-cap: "Analisis Bivariat 2×2 Skor Komposit Up7-ALBI (Skor 0–1 vs Skor 2) Lintas Skenario"

kable(bind_rows(up7_bin_list), format = "markdown")
```

```{r}
#| label: fig-up7-albi
#| fig-cap: "Gradasi Proporsi Penyakit Terkontrol (%) Menurut Skor Komposit Up7-ALBI pada S1, S3b, dan S6b"
#| fig-width: 8
#| fig-height: 4.5

ggplot(bind_rows(up7_plot_df), aes(x = Label_Skor, y = DCR, fill = Label_Skor)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = paste0(fmt_num(DCR, 1), "%\n(", Terkontrol, "/", N, ")")),
            vjust = -0.25, size = 3.2) +
  facet_wrap(~ Skenario) +
  scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
  scale_fill_manual(values = c("#1f77b4", "#ff7f0e", "#d62728")) +
  labs(x = "Skor Komposit Up7-ALBI", y = "Penyakit Terkontrol / DCR (%)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")
```

---
  
  ## 3. Regresi Logistik Biner Eksploratif (Multivariat Parsimonius)
  
  Tiga model diuji pada masing-masing kohort untuk membandingkan stabilitas prediktor dan nilai **AIC** (*Akaike Information Criterion* — semakin rendah semakin baik):
  * **Model 1:** `ALBI Derajat 1` + `log10(AFP)` kontinu + `Up-to-Seven (≤ 7)`
* **Model 2:** `Skor ALBI` kontinu + `log10(AFP)` kontinu + `Up-to-Seven (≤ 7)`
* **Model 3:** `Up7-ALBI (Skor 0–1 vs 2)` + `log10(AFP)` kontinu

*(Catatan interpretasi: pada `log10(AFP)`, aOR < 1,00 berarti setiap kenaikan 10 kali lipat kadar AFP menurunkan peluang pencapaian penyakit terkontrol.)*
  
  ```{r}
#| label: tbl-regresi-eksploratif
#| tbl-cap: "Hasil Regresi Logistik Biner Eksploratif Lintas Skenario S1, S3b, dan S6b"

tidy_glm <- function(fit, sken_nm, model_nm) {
  sm  <- summary(fit)$coefficients
  ci  <- suppressMessages(confint.default(fit))
  idx <- rownames(sm) != "(Intercept)"
  lbl_map <- c(
    "ALBI_KatALBI 1"                               = "ALBI Derajat 1 (vs 2–3)",
    "Skor_ALBI"                                    = "Skor ALBI kontinu (per +1 unit)",
    "AFP_log10"                                    = "log10(AFP) kontinu (per 10× lipat)",
    "UpToSeven_KatSesuai (≤ 7)"                    = "Up-to-Seven ≤ 7 (vs > 7)",
    "Up7_ALBI_BinUp7-ALBI 0–1 (Rendah–Menengah)"   = "Up7-ALBI Skor 0–1 (vs Skor 2)"
  )
  terms_raw <- rownames(sm)[idx]
  terms_lbl <- ifelse(terms_raw %in% names(lbl_map), unname(lbl_map[terms_raw]), terms_raw)
  or_v  <- exp(sm[idx, "Estimate"])
  lo_v  <- exp(ci[idx, 1])
  hi_v  <- exp(ci[idx, 2])
  p_v   <- sm[idx, "Pr(>|z|)"]
  
  tibble(
    Skenario   = sken_nm,
    Model      = model_nm,
    Prediktor  = terms_lbl,
    `aOR (IK 95%)` = paste0(fmt_num(or_v, 2), " (", fmt_num(lo_v, 2), "–", fmt_num(hi_v, 2), ")"),
    `Nilai p`  = paste0(fmt_p(p_v, 4), ifelse(p_v < 0.05, " *", "")),
    AIC        = ifelse(seq_along(terms_lbl) == 1, fmt_num(AIC(fit), 2), "")
  )
}

reg_all <- list()
aic_cmp <- list()

for (nm in names(cohorts)) {
  d <- cohorts[[nm]]
  m0_albi <- glm(Respon_Bin ~ ALBI_Kat, data = d, family = binomial())
  m1 <- glm(Respon_Bin ~ ALBI_Kat + AFP_log10 + UpToSeven_Kat, data = d, family = binomial())
  m2 <- glm(Respon_Bin ~ Skor_ALBI + AFP_log10 + UpToSeven_Kat, data = d, family = binomial())
  m3 <- glm(Respon_Bin ~ Up7_ALBI_Bin + AFP_log10, data = d, family = binomial())
  
  reg_all[[paste0(nm, "_1")]] <- tidy_glm(m1, nm, "Model 1 (ALBI kat + logAFP + Up7)")
  reg_all[[paste0(nm, "_2")]] <- tidy_glm(m2, nm, "Model 2 (ALBI kont + logAFP + Up7)")
  reg_all[[paste0(nm, "_3")]] <- tidy_glm(m3, nm, "Model 3 (Up7-ALBI + logAFP)")
  
  aic_cmp[[nm]] <- tibble(
    Skenario = nm,
    `AIC ALBI Tunggal` = fmt_num(AIC(m0_albi), 2),
    `AIC Model 1`      = fmt_num(AIC(m1), 2),
    `AIC Model 2`      = fmt_num(AIC(m2), 2),
    `AIC Model 3`      = fmt_num(AIC(m3), 2)
  )
}

kable(bind_rows(reg_all), format = "markdown")
```

---
  
  ## 4. Ringkasan Perbandingan AIC Model Lintas Skenario
  
  Semakin rendah nilai **AIC** dibandingkan model **ALBI Tunggal**, semakin baik peningkatan kualitas prediksi ketika faktor biologis tumor (AFP kontinu) dan beban tumor (*Up-to-Seven*) digabungkan:
  
  ```{r}
#| label: tbl-aic-summary
#| tbl-cap: "Perbandingan AIC Model ALBI Tunggal vs Model Eksploratif Multivariat pada S1, S3b, dan S6b"

kable(bind_rows(aic_cmp), format = "markdown")
```