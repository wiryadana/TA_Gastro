* Encoding: UTF-8.
* ==============================================================================.
* ANALISIS STATISTIK TESIS: SKOR ALBI PRA-TERAPI & RESPON LENVATINIB (n = 68)
* Konvensi Sel a: Baris 1 = Faktor Risiko (+), Kolom 1 = Penyakit Progresif (+)
* ==============================================================================.

* 1. DEFINISI LABEL VARIABEL & KATEGORI (AGAR OUTPUT RAPI SEPERTI LAMPIRAN).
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
* 2. EXPLORE & UJI NORMALITAS SHAPIRO-WILK (TOTAL & PER KELOMPOK - TABEL 5.1)
*    Catatan: /MISSING PAIRWISE wajib dipakai agar missing PIVKA-II (n=63)
*    tidak memangkas sampel variabel lain menjadi n=5.
* ==============================================================================.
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

* ==============================================================================.
* 3. UJI PERBANDINGAN VARIABEL NUMERIK ANTAR KELOMPOK LUARAN (TABEL 5.1).
* ==============================================================================.
* 3a. Distribusi Normal (Independent-Samples T Test: Usia & PNI).
T-TEST GROUPS=progresif(1 2)
  /MISSING=ANALYSIS
  /VARIABLES=usia skor_pni
  /CRITERIA=CI(.95).

* 3b. Distribusi Tidak Normal (Mann-Whitney U Test).
NPAR TESTS
  /M-W=kreatinin albumin bilirubin skor_albi afp pivka rdi BY progresif(1 2)
  /MISSING ANALYSIS.

* ==============================================================================.
* 4. DISTRIBUSI FREKUENSI & PROFIL VARIABEL KATEGORIK (TABEL 5.1 & TABEL 5.2).
* ==============================================================================.
FREQUENCIES VARIABLES=progresif respon_detail usia_kat jk_kat bclc_kat etio_kat
  ctp_kat ecog_kat albi_derajat albi_kat afp_kat pni_kat up7_kat mcci_kat rdi_kat
  /ORDER=ANALYSIS.

* Persentase Kolom (Column %) untuk Tabel 5.1.
CROSSTABS
  /TABLES=usia_kat jk_kat bclc_kat etio_kat ctp_kat ecog_kat
          albi_derajat albi_kat afp_kat pni_kat up7_kat mcci_kat rdi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT COLUMN
  /COUNT ROUND CELL.

* ==============================================================================.
* 5. ANALISIS BIVARIAT 2x2: ALBI & VARIABEL PERANCU (TABEL 5.3 & TABEL 5.4)
*    Persentase Baris (Row %) + Chi-Square / Fisher Exact + Relative Risk (RR).
* ==============================================================================.
CROSSTABS
  /TABLES=albi_kat usia_kat jk_kat bclc_kat etio_kat ctp_kat ecog_kat
          afp_kat pni_kat up7_kat mcci_kat rdi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* ==============================================================================.
* 6. ANALISIS SUBGRUP: mALBI, PER-PROTOCOL CT, & MORTALITAS DINI (TABEL 5.5).
* ==============================================================================.
* 6a. mALBI pada Kohort ITT (n = 68).
CROSSTABS
  /TABLES=malbi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* 6b. ALBI & mALBI pada Subgrup Per-Protocol CT (n = 51).
TEMPORARY.
SELECT IF (has_mrecist = 1).
CROSSTABS
  /TABLES=albi_kat malbi_kat BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* 6c. ALBI & mALBI terhadap Mortalitas Dini / Tanpa CT (n = 68).
CROSSTABS
  /TABLES=albi_kat malbi_kat BY mort_dini
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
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
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* ==============================================================================.
* 8. ANALISIS LANJUTAN 2: SKOR KOMPOSIT Up7-ALBI (TABEL 5.7 & GAMBAR 5.4).
* ==============================================================================.
* 8a. Gradasi 3 Strata (Skor 2 / Skor 1 / Skor 0).
*     Catatan: Jika SPSS Anda memasang modul Exact Tests, tambahkan "/METHOD=EXACT"
*     untuk menampilkan Fisher-Freeman-Halton Exact p = 0,042; uji tren dibaca pada
*     baris "Linear-by-Linear Association".
CROSSTABS
  /TABLES=up7_albi_3 BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.

* 8b. Perbandingan Bivariat 2x2 (Up7-ALBI Skor 2 vs Skor 0-1).
CROSSTABS
  /TABLES=up7_albi_bin BY progresif
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK
  /CELLS=COUNT ROW TOTAL
  /COUNT ROUND CELL.
