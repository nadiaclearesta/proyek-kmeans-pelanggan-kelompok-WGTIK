# PROYEK DATA MINING
# Segmentasi Pelanggan Menggunakan Algoritma K-Means
# Nama Anggota Kelompok:
# Nurul Firdasari S (103102400005)
# Nadia Clearesta S (103102400007)
# Fellycia Khoo (103102400010)
# Eliza Sekar A (103102400071)

# Memanggil package yang diperlukan
library(ggplot2)
library(dplyr)
library(factoextra)
library(cluster)

# Menampilkan beberapa data pertama
head(marketing_campaign)

# Menampilkan struktur dataset
str(marketing_campaign)

# Menampilkan statistik deskriptif dataset
summary(marketing_campaign)

# Memilih variabel yang digunakan untuk proses clustering
cluster_data <- marketing_campaign %>%
  select(
    Income,
    MntWines,
    MntFruits,
    MntMeatProducts,
    MntFishProducts,
    MntSweetProducts,
    MntGoldProds
  )

# Menghapus data yang memiliki nilai kosong (missing value)
cluster_data <- na.omit(cluster_data)

# Memastikan tidak ada missing value
sum(is.na(cluster_data))

# Melakukan normalisasi data agar setiap variabel memiliki skala yang sama
cluster_scaled <- scale(cluster_data)

# Menentukan jumlah cluster optimal menggunakan Elbow Method
fviz_nbclust(
  cluster_scaled,
  kmeans,
  method = "wss"
) +
  ggtitle("Menentukan Jumlah Cluster Menggunakan Elbow Method")

# Menetapkan seed agar hasil clustering konsisten
set.seed(123)

# Menjalankan algoritma K-Means dengan 3 cluster
kmeans_result <- kmeans(
  cluster_scaled,
  centers = 3,
  nstart = 25
)

# Menampilkan hasil clustering
kmeans_result

# Menambahkan label cluster ke dalam dataset
cluster_data$Cluster <- as.factor(
  kmeans_result$cluster
)

# Menampilkan beberapa data pertama setelah penambahan cluster
head(cluster_data)

# Menampilkan visualisasi hasil clustering
fviz_cluster(
  kmeans_result,
  data = cluster_scaled,
  main = "Hasil K-means Clustering Pelanggan"
)

# Menghitung rata-rata setiap variabel pada masing-masing cluster
cluster_summary <- cluster_data %>%
  group_by(Cluster) %>%
  summarise_all(mean)

# Menampilkan ringkasan karakteristik setiap cluster
cluster_summary

# Menampilkan jumlah anggota pada setiap cluster
table(cluster_data$Cluster)