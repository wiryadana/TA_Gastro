* Encoding: UTF-8.
* ==============================================================================.
* SYNTAX SPSS RINGKAS UNTUK LAMPIRAN TESIS (n = 68)
* ==============================================================================.

* 0. SEMBUNYIKAN LOG, WARNINGS, NOTES, & CASE PROCESSING SUMMARY SECARA OTOMATIS.
OMS
  /SELECT LOGS WARNINGS
  /DESTINATION VIEWER=NO
  /TAG='hide_logs'.

OMS
  /SELECT TABLES
  /IF SUBTYPES=['Notes' 'Case Processing Summary']
  /DESTINATION VIEWER=NO
  /TAG='hide_notes'.

* 1. DEFINISI LABEL VARIABEL & KATEGORI.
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
* 2. UJI NORMALITAS (SHAPIRO-WILK SAJA, TANPA GRAFIK Q-Q PLOT) & DESKRIPTIF RINGKAS.
* ==============================================================================.
OMS
  /SELECT CHARTS
  /DESTINATION VIEWER=NO
  /TAG='hide_qqplot'.

EXAMINE VARIABLES=usia kreatinin albumin bilirubin skor_albi afp pivka skor_pni rdi
  /PLOT NPPLOT
  /STATISTICS NONE
  /MISSING PAIRWISE
  /NOTOTAL.

OMSEND TAG=['hide_qqplot'].

* Deskriptif Numerik Total (1 tabel ringkas: N, Mean, SD, Median, Q1, Q3).
FREQUENCIES VARIABLES=usia kreatinin albumin bilirubin skor_albi afp pivka skor_pni rdi
  /FORMAT=NOTABLE
  /STATISTICS=MEAN STDDEV MEDIAN
  /PERCENTILES=25 50 75.

* Deskriptif Numerik per Kelompok Luaran (1 tabel gabungan).
SORT CASES BY progresif.
SPLIT FILE LAYERED BY progresif.
FREQUENCIES VARIABLES=usia kreatinin albumin bilirubin skor_albi afp pivka skor_pni rdi
  /FORMAT=NOTABLE
  /STATISTICS=MEAN STDDEV MEDIAN
  /PERCENTILES=25 50 75.
SPLIT FILE OFF.

* ==============================================================================.
* 3. UJI PERBANDINGAN NUMERIK ANTAR KELOMPOK (TABEL 5.1).
* ==============================================================================.
T-TEST GROUPS=progresif(1 2)
  /MISSING=ANALYSIS
  /VARIABLES=usia skor_pni
  /CRITERIA=CI(.95).

NPAR TESTS
  /M-W=kreatinin albumin bilirubin skor_albi afp pivka rdi BY progresif(1 2)
  /MISSING ANALYSIS.

* ==============================================================================.
* 4. DISTRIBUSI RESPON mRECIST (TABEL 5.2).
*    Variabel kategorik lain tidak perlu FREQUENCIES karena Total % ada di CROSSTABS.
* ==============================================================================.
FREQUENCIES VARIABLES=progresif respon_detail
  /ORDER=ANALYSIS.

* ==============================================================================.
* 5. GABUNGAN TABEL 5.1 (COLUMN %) + TABEL 5.3 & 5.4 (ROW %, CHI-SQUARE, RR).
* ==============================================================================.
* 5a. Variabel 3 Kategori (Derajat ALBI & Skor Komposit Up7-ALBI 3 Strata - tanpa RISK).
CROSSTABS
  /TABLES=albi_derajat up7_albi_3 BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT ROW COLUMN TOTAL
  /COUNT ROUND CELL.

* 5b. Semua Variabel Bivariat 2x2 (ALBI, Perancu, AFP Youden, & Up7-ALBI Biner).
CROSSTABS
  /TABLES=albi_kat usia_kat jk_kat bclc_kat etio_kat ctp_kat ecog_kat
          afp_kat afp_youden pni_kat up7_kat mcci_kat rdi_kat up7_albi_bin BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW COLUMN TOTAL
  /COUNT ROUND CELL.

* ==============================================================================.
* 6. ANALISIS SUBGRUP: mALBI, PER-PROTOCOL CT, & MORTALITAS DINI (TABEL 5.5).
* ==============================================================================.
CROSSTABS
  /TABLES=malbi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

TEMPORARY.
SELECT IF (has_mrecist = 1).
CROSSTABS
  /TABLES=albi_kat malbi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

CROSSTABS
  /TABLES=albi_kat malbi_kat BY mort_dini
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* ==============================================================================.
* 7. KURVA ROC AFP (AUC & IK 95% SAJA, TANPA TABEL KOORDINAT 68 BARIS).
*    Ubah /PLOT=NONE menjadi /PLOT=CURVE(REFERENCE) jika tetap ingin grafik ROC SPSS.
* ==============================================================================.
ROC afp BY progresif (1)
  /PLOT=NONE
  /PRINT=SE
  /CRITERIA=CUTOFF(INCLUDE) TESTPOS(LARGE) DISTRIBUTION(FREE) CI(95)
  /MISSING=EXCLUDE.

* AKTIFKAN KEMBALI OUTPUT NORMAL SPSS.
OMSEND TAG=['hide_logs' 'hide_notes'].
