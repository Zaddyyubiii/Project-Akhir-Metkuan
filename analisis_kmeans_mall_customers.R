# ================================================================
# ANALISIS K-MEANS CLUSTERING
# Dataset    : Mall Customer Segmentation
# Mata kuliah: Metode Kuantitatif
# Tujuan     : Mengelompokkan pelanggan mall berdasarkan karakteristik
#              numerik menggunakan metode K-Means Clustering.
# ================================================================


# ================================================================
# 0. PERSIAPAN LINGKUNGAN KERJA DAN LIBRARY
# ================================================================

# Membuat vektor berisi nama package yang dibutuhkan dalam analisis.
# ggplot2 digunakan untuk visualisasi grafik yang fleksibel dan rapi.
# factoextra digunakan untuk evaluasi cluster dan visualisasi cluster.
# cluster digunakan untuk menghitung Silhouette Score.
# dplyr digunakan untuk membuat ringkasan statistik per cluster.
packages_dibutuhkan <- c("ggplot2", "factoextra", "cluster", "dplyr")

# Menetapkan mirror CRAN agar install.packages() dapat berjalan otomatis.
# Tanpa baris ini, R kadang meminta pengguna memilih mirror secara manual.
options(repos = c(CRAN = "https://cloud.r-project.org"))

# Menentukan lokasi library lokal proyek agar instalasi package tidak diarahkan ke
# folder Program Files yang biasanya membutuhkan hak administrator.
# Folder ini akan dibuat di dalam direktori kerja tempat script dijalankan.
library_lokal_proyek <- file.path(getwd(), "r_library")

# Membuat folder library lokal proyek jika folder tersebut belum tersedia.
# Langkah ini membuat script lebih mudah dijalankan pada komputer Windows
# tanpa perlu membuka RStudio sebagai administrator.
dir.create(library_lokal_proyek, recursive = TRUE, showWarnings = FALSE)

# Menambahkan library lokal proyek ke daftar lokasi pencarian package R.
# Dengan demikian, package yang terpasang di folder proyek dapat langsung dipanggil.
.libPaths(c(library_lokal_proyek, .libPaths()))

# Mengecek package mana saja yang belum terpasang pada komputer.
# requireNamespace() mengembalikan TRUE jika package sudah tersedia.
packages_belum_terpasang <- packages_dibutuhkan[
  !sapply(packages_dibutuhkan, requireNamespace, quietly = TRUE)
]

# Jika ada package yang belum terpasang, baris ini akan mencoba memasangnya.
# Catatan: proses instalasi membutuhkan koneksi internet dan akses ke CRAN.
if (length(packages_belum_terpasang) > 0) {
  install.packages(packages_belum_terpasang, lib = library_lokal_proyek)
}

# Memanggil package ggplot2 agar fungsi ggplot() dapat digunakan.
library(ggplot2)

# Memanggil package factoextra agar fungsi fviz_nbclust() dan fviz_cluster()
# dapat digunakan untuk evaluasi dan visualisasi cluster.
library(factoextra)

# Memanggil package cluster agar fungsi silhouette() dapat digunakan.
library(cluster)

# Memanggil package dplyr agar proses agregasi data lebih mudah dibaca.
library(dplyr)

# Menetapkan seed agar proses random pada K-Means dapat direplikasi.
# Dengan seed yang sama, hasil cluster akan konsisten saat script dijalankan ulang.
set.seed(123)

# Membuat folder output untuk menyimpan grafik dan tabel hasil analisis.
# recursive = TRUE memastikan folder dibuat meskipun struktur folder belum ada.
# showWarnings = FALSE mencegah pesan peringatan jika folder sudah tersedia.
dir.create("output_kmeans", recursive = TRUE, showWarnings = FALSE)


# ================================================================
# 1. IMPOR DATA
# ================================================================

# Menyimpan lokasi file dataset dalam sebuah objek agar mudah dipanggil ulang.
# Path ditulis sebagai absolute path sesuai instruksi tugas.
# Tanda backslash pada Windows ditulis ganda agar terbaca benar oleh R.
path_dataset <- "C:\\Users\\Ayubi\\Documents\\Pratikum Metkuan\\Projek Akhir\\Mall_Customers.csv"

# Membaca dataset CSV dari direktori lokal menggunakan read.csv().
# check.names = FALSE dipakai agar nama kolom asli seperti "Annual Income (k$)"
# dan "Spending Score (1-100)" tetap dipertahankan.
mall_customers <- read.csv(path_dataset, check.names = FALSE)

# Menampilkan enam baris pertama untuk memastikan data berhasil dibaca.
print("Enam baris pertama dataset:")
print(head(mall_customers))

# Menampilkan struktur data, termasuk tipe data setiap kolom.
# Langkah ini penting untuk memastikan variabel numerik sudah terbaca sebagai numeric/integer.
print("Struktur dataset:")
str(mall_customers)

# Menampilkan ringkasan statistik awal untuk memahami sebaran data mentah.
print("Ringkasan statistik dataset awal:")
print(summary(mall_customers))


# ================================================================
# 2. PRAPEMROSESAN DATA
# ================================================================

# Menghitung jumlah missing values pada setiap kolom.
# Output ini digunakan untuk memeriksa apakah ada data kosong yang perlu ditangani.
jumlah_missing_per_kolom <- colSums(is.na(mall_customers))

# Menampilkan jumlah missing values pada setiap kolom.
print("Jumlah missing values pada setiap kolom:")
print(jumlah_missing_per_kolom)

# Menghapus baris yang memiliki missing values jika ditemukan.
# na.omit() digunakan agar algoritma K-Means tidak gagal akibat nilai NA.
# Jika tidak ada missing values, jumlah baris data tidak akan berubah.
mall_customers_bersih <- na.omit(mall_customers)

# Menampilkan jumlah baris sebelum dan sesudah penghapusan missing values.
# Informasi ini membantu menjelaskan apakah ada observasi yang dibuang.
print(paste("Jumlah baris sebelum penghapusan missing values:", nrow(mall_customers)))
print(paste("Jumlah baris setelah penghapusan missing values :", nrow(mall_customers_bersih)))

# Membuat salinan data bersih untuk diberi nama kolom yang lebih praktis.
# Penamaan ulang ini memudahkan pemanggilan kolom pada ggplot, dplyr, dan aggregate.
data_analisis <- mall_customers_bersih

# Mengubah nama kolom agar tidak mengandung spasi, tanda kurung, dan simbol khusus.
# CustomerID tetap disimpan untuk identifikasi, tetapi tidak digunakan dalam perhitungan jarak.
names(data_analisis) <- c(
  "CustomerID",
  "Gender",
  "Age",
  "Annual_Income",
  "Spending_Score"
)

# Menentukan variabel numerik yang relevan untuk clustering.
# CustomerID tidak digunakan karena hanya berfungsi sebagai identitas unik pelanggan.
# Gender tidak digunakan dalam model K-Means utama karena merupakan variabel kategorik.
# Variabel yang dipakai adalah Age, Annual Income, dan Spending Score.
variabel_clustering <- data_analisis %>%
  select(Age, Annual_Income, Spending_Score)

# Menampilkan ringkasan variabel yang akan digunakan untuk clustering.
# Tahap ini membantu memastikan hanya variabel relevan yang masuk ke model.
print("Ringkasan variabel yang digunakan untuk clustering:")
print(summary(variabel_clustering))

# Melakukan standarisasi data menggunakan fungsi scale().
# Standarisasi mengubah setiap variabel menjadi memiliki mean 0 dan standar deviasi 1.
# Langkah ini wajib karena K-Means menggunakan jarak Euclidean yang sensitif terhadap skala.
variabel_clustering_scaled <- scale(variabel_clustering)

# Mengubah hasil scale() menjadi data frame agar mudah diproses oleh fungsi lain.
variabel_clustering_scaled <- as.data.frame(variabel_clustering_scaled)

# Menampilkan ringkasan data setelah scaling.
# Nilai rata-rata tiap variabel seharusnya mendekati 0 setelah standarisasi.
print("Ringkasan variabel setelah standarisasi:")
print(summary(variabel_clustering_scaled))


# ================================================================
# 3. EVALUASI DAN PENENTUAN JUMLAH CLUSTER OPTIMAL
# ================================================================

# Menentukan rentang nilai k yang akan diuji.
# k = 1 digunakan untuk Elbow Method, sedangkan Silhouette membutuhkan minimal k = 2.
k_maksimum <- 10

# Menghitung total within-cluster sum of squares (WSS) untuk setiap nilai k.
# WSS mengukur seberapa rapat anggota cluster terhadap pusat clusternya.
# Nilai WSS yang lebih kecil berarti cluster lebih kompak.
wss <- sapply(1:k_maksimum, function(k) {
  kmeans(
    x = variabel_clustering_scaled,
    centers = k,
    nstart = 25
  )$tot.withinss
})

# Membuat tabel WSS agar nilai numeriknya dapat dilihat dan dilaporkan.
tabel_wss <- data.frame(
  Jumlah_Cluster_k = 1:k_maksimum,
  Total_Within_Sum_of_Squares = wss
)

# Menampilkan tabel WSS pada console.
print("Tabel nilai WSS untuk Elbow Method:")
print(tabel_wss)

# Menyimpan tabel WSS ke file CSV agar dapat dimasukkan ke lampiran laporan.
write.csv(
  tabel_wss,
  file = "output_kmeans/tabel_elbow_wss.csv",
  row.names = FALSE
)

# Membuat grafik Elbow Method menggunakan ggplot2.
# Titik belokan pada grafik dapat digunakan sebagai kandidat jumlah cluster optimal.
grafik_elbow <- ggplot(
  tabel_wss,
  aes(x = Jumlah_Cluster_k, y = Total_Within_Sum_of_Squares)
) +
  geom_line(color = "#2C7FB8", linewidth = 1) +
  geom_point(color = "#D95F0E", size = 3) +
  scale_x_continuous(breaks = 1:k_maksimum) +
  labs(
    title = "Evaluasi Jumlah Cluster dengan Elbow Method",
    x = "Jumlah Cluster (k)",
    y = "Total Within-Cluster Sum of Squares (WSS)"
  ) +
  theme_minimal(base_size = 12)

# Menampilkan grafik Elbow Method pada plot viewer.
print(grafik_elbow)

# Menyimpan grafik Elbow Method sebagai file PNG.
ggsave(
  filename = "output_kmeans/grafik_elbow_method.png",
  plot = grafik_elbow,
  width = 8,
  height = 5,
  dpi = 300
)

# Membuat grafik Elbow Method versi factoextra.
# Grafik ini berguna sebagai pembanding karena merupakan fungsi khusus evaluasi cluster.
grafik_elbow_factoextra <- fviz_nbclust(
  x = variabel_clustering_scaled,
  FUNcluster = kmeans,
  method = "wss",
  k.max = k_maksimum,
  nstart = 25
) +
  labs(
    title = "Elbow Method Menggunakan Factoextra",
    x = "Jumlah Cluster (k)",
    y = "Total Within-Cluster Sum of Squares (WSS)"
  ) +
  theme_minimal(base_size = 12)

# Menampilkan grafik Elbow Method versi factoextra.
print(grafik_elbow_factoextra)

# Menyimpan grafik Elbow Method versi factoextra.
ggsave(
  filename = "output_kmeans/grafik_elbow_factoextra.png",
  plot = grafik_elbow_factoextra,
  width = 8,
  height = 5,
  dpi = 300
)

# Menghitung rata-rata Silhouette Score untuk nilai k dari 2 sampai k maksimum.
# Silhouette Score mengukur seberapa baik objek berada dalam clusternya sendiri
# dibandingkan dengan cluster lain.
silhouette_scores <- sapply(2:k_maksimum, function(k) {
  model_kmeans_sementara <- kmeans(
    x = variabel_clustering_scaled,
    centers = k,
    nstart = 25
  )

  hasil_silhouette <- silhouette(
    x = model_kmeans_sementara$cluster,
    dist = dist(variabel_clustering_scaled)
  )

  mean(hasil_silhouette[, 3])
})

# Membuat tabel Silhouette Score untuk setiap nilai k yang diuji.
tabel_silhouette <- data.frame(
  Jumlah_Cluster_k = 2:k_maksimum,
  Rata_Rata_Silhouette_Score = silhouette_scores
)

# Menampilkan tabel Silhouette Score pada console.
print("Tabel rata-rata Silhouette Score:")
print(tabel_silhouette)

# Menyimpan tabel Silhouette Score ke file CSV.
write.csv(
  tabel_silhouette,
  file = "output_kmeans/tabel_silhouette_score.csv",
  row.names = FALSE
)

# Menentukan nilai k terbaik berdasarkan Silhouette Score tertinggi.
# Nilai ini digunakan sebagai keputusan objektif untuk model K-Means akhir.
k_terbaik <- tabel_silhouette$Jumlah_Cluster_k[
  which.max(tabel_silhouette$Rata_Rata_Silhouette_Score)
]

# Menampilkan nilai k terbaik berdasarkan Silhouette Score.
print(paste("Nilai k terbaik berdasarkan Silhouette Score adalah:", k_terbaik))

# Membuat grafik Silhouette Score menggunakan ggplot2.
# Puncak grafik menunjukkan nilai k dengan kualitas pemisahan cluster terbaik.
grafik_silhouette <- ggplot(
  tabel_silhouette,
  aes(x = Jumlah_Cluster_k, y = Rata_Rata_Silhouette_Score)
) +
  geom_line(color = "#238B45", linewidth = 1) +
  geom_point(color = "#D95F0E", size = 3) +
  geom_vline(
    xintercept = k_terbaik,
    linetype = "dashed",
    color = "#B30000",
    linewidth = 0.8
  ) +
  scale_x_continuous(breaks = 2:k_maksimum) +
  labs(
    title = "Evaluasi Jumlah Cluster dengan Silhouette Score",
    subtitle = paste("Nilai k terbaik berdasarkan skor tertinggi:", k_terbaik),
    x = "Jumlah Cluster (k)",
    y = "Rata-rata Silhouette Score"
  ) +
  theme_minimal(base_size = 12)

# Menampilkan grafik Silhouette Score pada plot viewer.
print(grafik_silhouette)

# Menyimpan grafik Silhouette Score sebagai file PNG.
ggsave(
  filename = "output_kmeans/grafik_silhouette_score.png",
  plot = grafik_silhouette,
  width = 8,
  height = 5,
  dpi = 300
)

# Membuat grafik Silhouette Score versi factoextra sebagai visualisasi tambahan.
grafik_silhouette_factoextra <- fviz_nbclust(
  x = variabel_clustering_scaled,
  FUNcluster = kmeans,
  method = "silhouette",
  k.max = k_maksimum,
  nstart = 25
) +
  labs(
    title = "Silhouette Score Menggunakan Factoextra",
    x = "Jumlah Cluster (k)",
    y = "Rata-rata Silhouette Score"
  ) +
  theme_minimal(base_size = 12)

# Menampilkan grafik Silhouette Score versi factoextra.
print(grafik_silhouette_factoextra)

# Menyimpan grafik Silhouette Score versi factoextra.
ggsave(
  filename = "output_kmeans/grafik_silhouette_factoextra.png",
  plot = grafik_silhouette_factoextra,
  width = 8,
  height = 5,
  dpi = 300
)


# ================================================================
# 4. PENERAPAN K-MEANS CLUSTERING
# ================================================================

# Membangun model K-Means akhir menggunakan nilai k terbaik.
# centers = k_terbaik berarti jumlah cluster mengikuti hasil evaluasi Silhouette.
# nstart = 25 berarti algoritma dijalankan 25 kali dengan titik awal berbeda,
# lalu R memilih hasil dengan total WSS terbaik.
model_kmeans_final <- kmeans(
  x = variabel_clustering_scaled,
  centers = k_terbaik,
  nstart = 25
)

# Menampilkan hasil utama model K-Means.
# Output mencakup ukuran cluster, pusat cluster, dan nilai variasi dalam cluster.
print("Ringkasan model K-Means final:")
print(model_kmeans_final)

# Menambahkan hasil label cluster ke data asli yang sudah dibersihkan.
# factor() digunakan agar cluster diperlakukan sebagai kategori pada visualisasi.
data_hasil_cluster <- data_analisis %>%
  mutate(Cluster = factor(model_kmeans_final$cluster))

# Menampilkan enam baris pertama data yang sudah memiliki label cluster.
print("Enam baris pertama data dengan label cluster:")
print(head(data_hasil_cluster))

# Menyimpan data lengkap dengan label cluster ke file CSV.
write.csv(
  data_hasil_cluster,
  file = "output_kmeans/data_hasil_cluster.csv",
  row.names = FALSE
)


# ================================================================
# 5. VISUALISASI HASIL CLUSTERING
# ================================================================

# Membuat scatter plot utama menggunakan Annual Income dan Spending Score.
# Grafik ini umum digunakan pada dataset Mall Customers karena dua variabel ini
# langsung menggambarkan daya beli dan perilaku belanja pelanggan.
grafik_cluster_income_spending <- ggplot(
  data_hasil_cluster,
  aes(
    x = Annual_Income,
    y = Spending_Score,
    color = Cluster
  )
) +
  geom_point(size = 3, alpha = 0.85) +
  labs(
    title = "Hasil K-Means Clustering Pelanggan Mall",
    subtitle = paste("Visualisasi berdasarkan Annual Income dan Spending Score dengan k =", k_terbaik),
    x = "Pendapatan Tahunan (k$)",
    y = "Skor Pengeluaran (1-100)",
    color = "Cluster"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )

# Menampilkan scatter plot cluster pada plot viewer.
print(grafik_cluster_income_spending)

# Menyimpan scatter plot cluster sebagai file PNG.
ggsave(
  filename = "output_kmeans/grafik_cluster_income_spending.png",
  plot = grafik_cluster_income_spending,
  width = 8,
  height = 5,
  dpi = 300
)

# Membuat scatter plot tambahan antara Age dan Spending Score.
# Grafik ini membantu melihat apakah usia berkaitan dengan pola pengeluaran.
grafik_cluster_age_spending <- ggplot(
  data_hasil_cluster,
  aes(
    x = Age,
    y = Spending_Score,
    color = Cluster
  )
) +
  geom_point(size = 3, alpha = 0.85) +
  labs(
    title = "Pola Cluster Berdasarkan Usia dan Skor Pengeluaran",
    subtitle = paste("Visualisasi tambahan hasil K-Means dengan k =", k_terbaik),
    x = "Usia Pelanggan",
    y = "Skor Pengeluaran (1-100)",
    color = "Cluster"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )

# Menampilkan scatter plot Age dan Spending Score.
print(grafik_cluster_age_spending)

# Menyimpan scatter plot Age dan Spending Score sebagai file PNG.
ggsave(
  filename = "output_kmeans/grafik_cluster_age_spending.png",
  plot = grafik_cluster_age_spending,
  width = 8,
  height = 5,
  dpi = 300
)

# Membuat visualisasi cluster menggunakan factoextra.
# Karena data memiliki tiga variabel numerik, factoextra menggunakan PCA
# untuk memproyeksikan cluster ke dalam bidang dua dimensi.
grafik_cluster_factoextra <- fviz_cluster(
  object = model_kmeans_final,
  data = variabel_clustering_scaled,
  geom = "point",
  ellipse.type = "convex",
  palette = "jco",
  ggtheme = theme_minimal(base_size = 12)
) +
  labs(
    title = "Visualisasi Cluster K-Means dengan Factoextra",
    subtitle = paste("Proyeksi dua dimensi berbasis data yang telah distandarisasi, k =", k_terbaik),
    x = "Dimensi 1",
    y = "Dimensi 2",
    color = "Cluster",
    fill = "Cluster"
  )

# Menampilkan visualisasi cluster factoextra.
print(grafik_cluster_factoextra)

# Menyimpan visualisasi cluster factoextra sebagai file PNG.
ggsave(
  filename = "output_kmeans/grafik_cluster_factoextra.png",
  plot = grafik_cluster_factoextra,
  width = 8,
  height = 5,
  dpi = 300
)


# ================================================================
# 6. AGREGASI DAN RINGKASAN HASIL CLUSTER
# ================================================================

# Membuat tabel ringkasan menggunakan dplyr.
# Tabel ini berisi jumlah anggota cluster dan rata-rata variabel utama.
# Nilai rata-rata membantu proses interpretasi karakteristik setiap cluster.
ringkasan_cluster_dplyr <- data_hasil_cluster %>%
  group_by(Cluster) %>%
  summarise(
    Jumlah_Pelanggan = n(),
    Rata_Rata_Usia = mean(Age),
    Rata_Rata_Pendapatan_Tahunan = mean(Annual_Income),
    Rata_Rata_Skor_Pengeluaran = mean(Spending_Score),
    .groups = "drop"
  ) %>%
  arrange(Cluster)

# Menampilkan tabel ringkasan cluster hasil dplyr.
print("Tabel ringkasan cluster menggunakan dplyr:")
print(ringkasan_cluster_dplyr)

# Menyimpan tabel ringkasan dplyr ke file CSV.
write.csv(
  ringkasan_cluster_dplyr,
  file = "output_kmeans/ringkasan_cluster_dplyr.csv",
  row.names = FALSE
)

# Membuat tabel ringkasan alternatif menggunakan fungsi aggregate().
# Bagian ini disediakan karena aggregate() sering digunakan pada analisis dasar R.
ringkasan_cluster_aggregate <- aggregate(
  x = data_hasil_cluster[, c("Age", "Annual_Income", "Spending_Score")],
  by = list(Cluster = data_hasil_cluster$Cluster),
  FUN = mean
)

# Mengubah nama kolom agar lebih informatif untuk laporan.
names(ringkasan_cluster_aggregate) <- c(
  "Cluster",
  "Rata_Rata_Usia",
  "Rata_Rata_Pendapatan_Tahunan",
  "Rata_Rata_Skor_Pengeluaran"
)

# Menampilkan tabel ringkasan cluster hasil aggregate().
print("Tabel ringkasan cluster menggunakan aggregate:")
print(ringkasan_cluster_aggregate)

# Menyimpan tabel ringkasan aggregate ke file CSV.
write.csv(
  ringkasan_cluster_aggregate,
  file = "output_kmeans/ringkasan_cluster_aggregate.csv",
  row.names = FALSE
)

# Membuat tabel jumlah pelanggan pada setiap cluster.
# Tabel frekuensi ini membantu melihat apakah cluster yang terbentuk seimbang atau tidak.
jumlah_anggota_cluster <- table(data_hasil_cluster$Cluster)

# Menampilkan jumlah anggota cluster.
print("Jumlah anggota pada setiap cluster:")
print(jumlah_anggota_cluster)


# ================================================================
# 7. CATATAN INTERPRETASI OTOMATIS UNTUK MEMBANTU LAPORAN
# ================================================================

# Menampilkan catatan singkat agar pengguna memahami cara membaca ringkasan.
# Interpretasi akhir tetap perlu ditulis berdasarkan nilai rata-rata pada tabel.
cat("\n")
cat("Catatan interpretasi:\n")
cat("- Cluster dengan rata-rata pendapatan tinggi dan skor pengeluaran tinggi dapat dianggap sebagai pelanggan potensial/loyal.\n")
cat("- Cluster dengan rata-rata pendapatan tinggi tetapi skor pengeluaran rendah dapat menjadi target strategi promosi khusus.\n")
cat("- Cluster dengan rata-rata pendapatan rendah tetapi skor pengeluaran tinggi perlu dianalisis dari sisi perilaku konsumtif.\n")
cat("- Cluster dengan rata-rata pendapatan rendah dan skor pengeluaran rendah cenderung memiliki kontribusi belanja lebih kecil.\n")
cat("- Gunakan tabel ringkasan cluster untuk memberi nama dan menjelaskan karakteristik tiap cluster secara objektif.\n")

# Menampilkan lokasi file output agar pengguna mudah menemukan grafik dan tabel hasil analisis.
cat("\n")
cat("Analisis selesai. Grafik dan tabel hasil analisis tersimpan di folder: output_kmeans\n")
