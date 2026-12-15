* Encoding: UTF-8.
* ==============================================================================.
* LAMPIRAN 5: ANALISIS STATISTIK TESIS ALBI - LENVATINIB (n = 68)
* Konvensi Sel a: Baris 1 = Faktor Risiko (+), Kolom 1 = Penyakit Progresif (+)
* IK 95% RR: Metode Score Koopman (1984) via SPSS Native MATRIX + SUMMARIZE
* ==============================================================================.

DATASET NAME data_utama.

* 1. LABEL VARIABEL & KATEGORI.
VARIABLE LABELS
  usia          "Usia saat diagnosis (tahun)"
  kreatinin     "Kreatinin serum (mg/dL)"
  albumin       "Albumin serum (g/dL)"
  bilirubin     "Bilirubin total (mg/dL)"
  skor_albi     "Skor ALBI pra-terapi"
  afp           "Kadar AFP pra-terapi (ng/mL)"
  pivka         "Kadar PIVKA-II pra-terapi (mAU/mL)"
  skor_pni      "Prognostic Nutritional Index (PNI)"
  rdi           "Relative Dose Intensity 12 minggu (%)"
  progresif     "Respon Terapi Lenvatinib 12-16 Minggu (ITT)"
  respon_detail "Distribusi Detail Respon mRECIST (ITT)"
  mort_dini     "Mortalitas Dini / Tanpa CT Evaluasi"
  has_mrecist   "Status Evaluasi CT Scan (Per-Protocol)"
  albi_kat      "Kategori Skor ALBI Pra-Terapi"
  albi_derajat  "Derajat ALBI (3 / 2 / 1)"
  malbi_kat     "Kategori Modified ALBI (mALBI)"
  usia_kat      "Kategori Usia saat Diagnosis"
  jk_kat        "Jenis Kelamin"
  bclc_kat      "Stadium BCLC"
  etio_kat      "Etiologi KSH"
  ctp_kat       "Skor Child-Pugh (CTP)"
  ecog_kat      "Status Performa ECOG"
  afp_kat       "Kadar AFP Pra-Terapi (Ambang REFLECT 400 ng/mL)"
  afp_youden    "Kadar AFP Pra-Terapi (Titik Potong Youden 66,5 ng/mL)"
  pni_kat       "Kategori Prognostic Nutritional Index (PNI)"
  up7_kat       "Beban Tumor (Kriteria Up-to-Seven)"
  mcci_kat      "Komorbiditas (mCCI)"
  rdi_kat       "Kategori RDI 12 Minggu"
  up7_albi_3    "Stratifikasi Skor Komposit Up7-ALBI (3 Strata)"
  up7_albi_bin  "Skor Komposit Up7-ALBI (Skor 2 vs Skor 0-1)".

VALUE LABELS
  progresif     1 "Penyakit Progresif" 2 "Penyakit Terkontrol" /
  mort_dini     1 "Meninggal / Tanpa CT (ITT)" 2 "Menjalani CT Evaluasi" /
  has_mrecist   1 "Per-Protocol (Ada CT)" 0 "Tanpa CT (ITT)" /
  respon_detail 1 "Progressive Disease (CT Evaluasi)"
                2 "Meninggal / Tanpa CT (ITT)"
                3 "Complete Response (CR)"
                4 "Partial Response (PR)"
                5 "Stable Disease (SD)" /
  albi_kat      1 "ALBI Derajat 2-3 (> -2,60)" 2 "ALBI Derajat 1 (<= -2,60)" /
  albi_derajat  1 "Derajat 3" 2 "Derajat 2" 3 "Derajat 1" /
  malbi_kat     1 "mALBI 2b-3 (> -2,27)" 2 "mALBI 1-2a (<= -2,27)" /
  usia_kat      1 ">= 60 tahun" 2 "< 60 tahun" /
  jk_kat        1 "Laki-laki" 2 "Perempuan" /
  bclc_kat      1 "BCLC C" 2 "BCLC B" /
  etio_kat      1 "Viral" 2 "Non-viral" /
  ctp_kat       1 "CTP B" 2 "CTP A" /
  ecog_kat      1 "ECOG >= 2" 2 "ECOG 0-1" /
  afp_kat       1 "AFP >= 400 ng/mL" 2 "AFP < 400 ng/mL" /
  afp_youden    1 "AFP >= 66,5 ng/mL" 2 "AFP < 66,5 ng/mL" /
  pni_kat       1 "PNI Buruk (< 49,75)" 2 "PNI Baik (>= 49,75)" /
  up7_kat       1 "Tidak Sesuai (> 7)" 2 "Sesuai (<= 7)" /
  mcci_kat      1 "mCCI Tinggi (>= 2)" 2 "mCCI Rendah (0-1)" /
  rdi_kat       1 "RDI <= 66,7%" 2 "RDI > 66,7%" /
  up7_albi_3    1 "Skor 2 (Up-to-Seven > 7 & ALBI 2-3)"
                2 "Skor 1 (Salah satu faktor risiko)"
                3 "Skor 0 (Up-to-Seven <= 7 & ALBI 1)" /
  up7_albi_bin  1 "Up7-ALBI Skor 2 (Risiko Tinggi)"
                2 "Up7-ALBI Skor 0-1 (Risiko Rendah-Menengah)".
EXECUTE.

* ==============================================================================.
* 2. EXPLORE & UJI NORMALITAS SHAPIRO-WILK (TABEL 5.1)
*    OMS menyembunyikan grafik Q-Q Plot/Boxplot agar lampiran ringkas.
* ==============================================================================.
OMS /SELECT CHARTS
  /IF COMMANDS=['Explore']
  /DESTINATION VIEWER=NO.

EXAMINE VARIABLES=usia kreatinin albumin bilirubin skor_albi afp pivka skor_pni rdi
  /PLOT NPPLOT
  /STATISTICS DESCRIPTIVES
  /PERCENTILES(25,50,75) HAVERAGE
  /CINTERVAL 95
  /MISSING PAIRWISE
  /NOTOTAL.

EXAMINE VARIABLES=usia kreatinin albumin bilirubin skor_albi afp pivka skor_pni rdi BY progresif
  /PLOT NONE
  /STATISTICS DESCRIPTIVES
  /PERCENTILES(25,50,75) HAVERAGE
  /CINTERVAL 95
  /MISSING PAIRWISE
  /NOTOTAL.

OMSEND.

* ==============================================================================.
* 3. UJI PERBANDINGAN VARIABEL NUMERIK ANTAR KELOMPOK LUARAN (TABEL 5.1).
* ==============================================================================.
T-TEST GROUPS=progresif(1 2)
  /MISSING=ANALYSIS
  /VARIABLES=usia skor_pni
  /CRITERIA=CI(.95).

NPAR TESTS
  /M-W=kreatinin albumin bilirubin skor_albi afp pivka rdi BY progresif(1 2)
  /MISSING ANALYSIS.

* ==============================================================================.
* 4. DISTRIBUSI FREKUENSI & PROFIL KOLOM VARIABEL KATEGORIK (TABEL 5.1 & 5.2).
* ==============================================================================.
FREQUENCIES VARIABLES=progresif respon_detail usia_kat jk_kat bclc_kat etio_kat
  ctp_kat ecog_kat albi_derajat albi_kat afp_kat pni_kat up7_kat mcci_kat rdi_kat
  /ORDER=ANALYSIS.

CROSSTABS
  /TABLES=usia_kat jk_kat bclc_kat etio_kat ctp_kat ecog_kat
          albi_derajat albi_kat afp_kat pni_kat up7_kat mcci_kat rdi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT COLUMN
  /COUNT ROUND CELL.

* ==============================================================================.
* 5. TABEL SILANG 2x2 & UJI CHI-SQUARE / FISHER EXACT (TABEL 5.3 & 5.4)
*    Catatan: Opsi RISK tidak dipakai di sini agar tidak memunculkan IK Wald;
*    nilai RR & IK 95% metode score Koopman dihitung pada Bagian 9.
* ==============================================================================.
CROSSTABS
  /TABLES=albi_kat usia_kat jk_kat bclc_kat etio_kat ctp_kat ecog_kat
          afp_kat pni_kat up7_kat mcci_kat rdi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* ==============================================================================.
* 6. ANALISIS SUBGRUP: mALBI, PER-PROTOCOL CT, & MORTALITAS DINI (TABEL 5.5).
* ==============================================================================.
CROSSTABS
  /TABLES=malbi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

TEMPORARY.
SELECT IF (has_mrecist = 1).
CROSSTABS
  /TABLES=albi_kat malbi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

CROSSTABS
  /TABLES=albi_kat malbi_kat BY mort_dini
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* ==============================================================================.
* 7. ANALISIS LANJUTAN 1: KURVA ROC & TITIK POTONG AFP (TABEL 5.6 & GAMBAR 5.3).
* ==============================================================================.
ROC afp BY progresif (1)
  /PLOT=CURVE(REFERENCE)
  /PRINT=SE COORDINATES
  /CRITERIA=CUTOFF(INCLUDE) TESTPOS(LARGE) DISTRIBUTION(FREE) CI(95)
  /MISSING=EXCLUDE.

CROSSTABS
  /TABLES=afp_kat afp_youden BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* ==============================================================================.
* 8. ANALISIS LANJUTAN 2: SKOR KOMPOSIT Up7-ALBI (TABEL 5.7 & GAMBAR 5.4).
* ==============================================================================.
CROSSTABS
  /TABLES=up7_albi_3 up7_albi_bin BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* ==============================================================================.
* 9. ESTIMASI RELATIVE RISK (RR) & IK 95% METODE SCORE KOOPMAN (1984)
*    Menghasilkan tabel native SPSS yang 100% identik dengan Tabel 5.3 - 5.7.
* ==============================================================================.
DATASET DECLARE hasil_koopman.

MATRIX.
  /* Ambil 15 variabel prediktor + 3 variabel luaran/filter dari dataset aktif */
  GET dat /VARIABLES=albi_kat usia_kat jk_kat bclc_kat etio_kat ctp_kat ecog_kat
                     afp_kat pni_kat up7_kat mcci_kat rdi_kat malbi_kat
                     afp_youden up7_albi_bin progresif mort_dini has_mrecist
          /MISSING=OMIT.

  COMPUTE n_all = NROW(dat).
  COMPUTE z_crit = 1.9599639845.

  /* Pemetaan 19 perbandingan (Tabel 5.3 s.d. Tabel 5.7) */
  COMPUTE col_x  = {1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11; 12; 13; 1; 13; 1; 13; 14; 15}.
  COMPUTE col_y  = {16; 16; 16; 16; 16; 16; 16; 16; 16; 16; 16; 16; 16; 16; 16; 17; 17; 16; 16}.
  COMPUTE pp_flg = {0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 1; 1; 0; 0; 0; 0}.

  COMPUTE res = MAKE(19, 11, 0).

  LOOP k = 1 TO 19.
    COMPUTE xv = dat(:, col_x(k)).
    COMPUTE yv = dat(:, col_y(k)).

    DO IF (pp_flg(k) = 1).
      COMPUTE filt = (dat(:, 18) = 1).
    ELSE.
      COMPUTE filt = MAKE(n_all, 1, 1).
    END IF.

    /* Sel tabel 2x2: a = Risiko(+) Efek(+), b = Risiko(+) Efek(-), dst. */
    COMPUTE a      = CSUM((xv = 1) &* (yv = 1) &* filt).
    COMPUTE b      = CSUM((xv = 1) &* (yv = 2) &* filt).
    COMPUTE c      = CSUM((xv = 2) &* (yv = 1) &* filt).
    COMPUTE d_cell = CSUM((xv = 2) &* (yv = 2) &* filt).

    COMPUTE n1    = a + b.
    COMPUTE n2    = c + d_cell.
    COMPUTE n_tot = n1 + n2.
    COMPUTE p1    = a / n1.
    COMPUTE p2    = c / n2.
    COMPUTE rr    = p1 / p2.

    /* Pencarian batas bawah IK 95% Score Koopman dengan biseksi (60 iterasi) */
    COMPUTE lo_l = 0.0001.
    COMPUTE lo_r = rr.
    LOOP iter = 1 TO 60.
      COMPUTE mid   = (lo_l + lo_r) / 2.
      COMPUTE A_val = n_tot * mid.
      COMPUTE B_val = -(n1 * mid + a + n2 + c * mid).
      COMPUTE C_val = a + c.
      COMPUTE disc  = B_val * B_val - 4 * A_val * C_val.
      DO IF (disc < 0).
        COMPUTE disc = 0.
      END IF.
      COMPUTE p2_t = (-B_val - SQRT(disc)) / (2 * A_val).
      COMPUTE p1_t = mid * p2_t.
      DO IF (p1_t < 0.0000000001).
        COMPUTE p1_t = 0.0000000001.
      END IF.
      DO IF (p1_t > 0.9999999999).
        COMPUTE p1_t = 0.9999999999.
      END IF.
      DO IF (p2_t < 0.0000000001).
        COMPUTE p2_t = 0.0000000001.
      END IF.
      DO IF (p2_t > 0.9999999999).
        COMPUTE p2_t = 0.9999999999.
      END IF.
      COMPUTE v_val = (p1_t * (1 - p1_t)) / n1 + (mid * mid * p2_t * (1 - p2_t)) / n2.
      COMPUTE z_val = (p1 - mid * p2) / SQRT(v_val).
      DO IF (z_val > z_crit).
        COMPUTE lo_l = mid.
      ELSE.
        COMPUTE lo_r = mid.
      END IF.
    END LOOP.
    COMPUTE ci_lo = (lo_l + lo_r) / 2.

    /* Pencarian batas atas IK 95% Score Koopman dengan biseksi (60 iterasi) */
    COMPUTE hi_l = rr.
    COMPUTE hi_r = 100.
    LOOP iter = 1 TO 60.
      COMPUTE mid   = (hi_l + hi_r) / 2.
      COMPUTE A_val = n_tot * mid.
      COMPUTE B_val = -(n1 * mid + a + n2 + c * mid).
      COMPUTE C_val = a + c.
      COMPUTE disc  = B_val * B_val - 4 * A_val * C_val.
      DO IF (disc < 0).
        COMPUTE disc = 0.
      END IF.
      COMPUTE p2_t = (-B_val - SQRT(disc)) / (2 * A_val).
      COMPUTE p1_t = mid * p2_t.
      DO IF (p1_t < 0.0000000001).
        COMPUTE p1_t = 0.0000000001.
      END IF.
      DO IF (p1_t > 0.9999999999).
        COMPUTE p1_t = 0.9999999999.
      END IF.
      DO IF (p2_t < 0.0000000001).
        COMPUTE p2_t = 0.0000000001.
      END IF.
      DO IF (p2_t > 0.9999999999).
        COMPUTE p2_t = 0.9999999999.
      END IF.
      COMPUTE v_val = (p1_t * (1 - p1_t)) / n1 + (mid * mid * p2_t * (1 - p2_t)) / n2.
      COMPUTE z_val = (p1 - mid * p2) / SQRT(v_val).
      DO IF (z_val > -z_crit).
        COMPUTE hi_l = mid.
      ELSE.
        COMPUTE hi_r = mid.
      END IF.
    END LOOP.
    COMPUTE ci_hi = (hi_l + hi_r) / 2.

    COMPUTE res(k, :) = {k, n_tot, a, b, c, d_cell, 100 * p1, 100 * p2, rr, ci_lo, ci_hi}.
  END LOOP.

  SAVE res /OUTFILE=hasil_koopman
           /VARIABLES=var_id n_tot a b c d pct_risk pct_ref rr ci_low ci_high.
END MATRIX.

* Tampilkan hasil Koopman sebagai tabel pivot native SPSS berlabel lengkap.
DATASET ACTIVATE hasil_koopman.

VARIABLE LABELS
  var_id   "Analisis / Variabel Perbandingan"
  n_tot    "n"
  a        "Sel a"
  b        "Sel b"
  c        "Sel c"
  d        "Sel d"
  pct_risk "Insidens Risiko (%)"
  pct_ref  "Insidens Referensi (%)"
  rr       "Relative Risk (RR)"
  ci_low   "IK 95% Bawah (Koopman)"
  ci_high  "IK 95% Atas (Koopman)".

VALUE LABELS var_id
  1  "Tabel 5.3: ALBI Derajat 2-3 vs 1 (ITT - Progresif)"
  2  "Tabel 5.4: Usia >= 60 vs < 60 tahun"
  3  "Tabel 5.4: Jenis Kelamin (Laki-laki vs Perempuan)"
  4  "Tabel 5.4: Stadium BCLC (C vs B)"
  5  "Tabel 5.4: Etiologi KSH (Viral vs Non-viral)"
  6  "Tabel 5.4: Skor Child-Pugh (CTP B vs A)"
  7  "Tabel 5.4: Status Performa ECOG (>= 2 vs 0-1)"
  8  "Tabel 5.4/5.6: Kadar AFP >= 400 vs < 400 ng/mL (REFLECT)"
  9  "Tabel 5.4: PNI Buruk (< 49,75) vs Baik (>= 49,75)"
  10 "Tabel 5.4: Up-to-Seven > 7 vs <= 7"
  11 "Tabel 5.4: mCCI Tinggi (>= 2) vs Rendah (0-1)"
  12 "Tabel 5.4: RDI 12 Minggu <= 66,7% vs > 66,7%"
  13 "Tabel 5.5: mALBI 2b-3 vs 1-2a (ITT - Progresif)"
  14 "Tabel 5.5: ALBI Derajat 2-3 vs 1 (Per-Protocol CT)"
  15 "Tabel 5.5: mALBI 2b-3 vs 1-2a (Per-Protocol CT)"
  16 "Tabel 5.5: ALBI Derajat 2-3 vs 1 (Mortalitas Dini)"
  17 "Tabel 5.5: mALBI 2b-3 vs 1-2a (Mortalitas Dini)"
  18 "Tabel 5.6: Kadar AFP >= 66,5 vs < 66,5 ng/mL (Youden)"
  19 "Tabel 5.7: Up7-ALBI Skor 2 vs Skor 0-1 (Progresif)".

FORMATS n_tot a b c d (F8.0) pct_risk pct_ref (F8.1) rr ci_low ci_high (F8.2).

SUMMARIZE
  /TABLES=var_id n_tot a b c d pct_risk pct_ref rr ci_low ci_high
  /FORMAT=VALIDLIST NOCASENUM NOTOTAL
  /TITLE='Risk Estimate: Relative Risk (RR) dengan IK 95% Metode Score Koopman'
  /MISSING=VARIABLE
  /CELLS=NONE.

* Kembalikan fokus ke dataset utama.
DATASET ACTIVATE data_utama.
