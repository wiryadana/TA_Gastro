library(googlesheets4)
library(dplyr)

url_sheet <- "https://docs.google.com/spreadsheets/d/1A6WNMCTLlWBLoow7D_ak3Yjy1DNDGgSv26aveFiQTJY/edit?gid=0#gid=0"
d68 <- read_sheet(url_sheet, sheet = "MAIN_68", range = "A:AF", col_types = "c") %>%
  filter(!is.na(RM) & trimws(RM) != "")

to_num <- function(x) {
  s <- trimws(as.character(x))
  s[s %in% c("", "-", "NA", "N/A", "Tidak ada")] <- NA_character_
  s <- ifelse(grepl(",", s) & grepl("\\.", s), gsub(",", "", s), gsub(",", ".", s))
  suppressWarnings(as.numeric(s))
}

cek_5 <- d68 %>%
  mutate(
    Baris_Sheet = row_number() + 1,
    Alb = to_num(ALBUMIN_G_DL),
    Bil = to_num(BILIRUBIN_TOTAL_MG_DL),
    ALBI_Sheet = to_num(SKOR_ALBI),
    ALBI_OK = (!is.na(Alb) & !is.na(Bil) & Bil > 0) | !is.na(ALBI_Sheet),
    Prior_Tx = grepl("tace|reseksi|ablasi|rfa|sbrt|tare|operasi|peit",
                     coalesce(RIWAYAT_TERAPI_SEBELUMNYA, ""), ignore.case = TRUE),
    Alasan = case_when(
      !ALBI_OK & Prior_Tx ~ "ALBI kosong + Prior Tx",
      !ALBI_OK            ~ "ALBI tidak tersedia",
      Prior_Tx            ~ paste0("Prior Tx: ", RIWAYAT_TERAPI_SEBELUMNYA),
      TRUE                ~ NA_character_
    )
  ) %>%
  filter(!is.na(Alasan)) %>%
  select(Baris_Sheet, NO, RM, NAMA_INISIAL, Alasan)

print(cek_5)
cat("Sisa setelah 5 pasien ini dihapus:", nrow(d68) - nrow(cek_5), "\n")