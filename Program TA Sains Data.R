

# A. DATA DICTIONARY

#  Menentukan lokasi folder dataset
folder <- "C:/Users/USER/Downloads/Brazilian-E-Commerce-Public-Dataset-by-Olist-main/Brazilian-E-Commerce-Public-Dataset-by-Olist-main"

# Memeriksa apakah folder tersedia
if (!dir.exists(folder)) {
  stop("Folder dataset tidak ditemukan. Periksa kembali lokasi folder!")
}

# Membaca seluruh dataset
orders <- read.csv(
  file.path(folder, "olist_orders_dataset.csv"),
  stringsAsFactors = FALSE
)

customers <- read.csv(
  file.path(folder, "olist_customers_dataset.csv"),
  stringsAsFactors = FALSE
)

order_items <- read.csv(
  file.path(folder, "olist_order_items_dataset.csv"),
  stringsAsFactors = FALSE
)

products <- read.csv(
  file.path(folder, "olist_products_dataset.csv"),
  stringsAsFactors = FALSE
)

order_reviews <- read.csv(
  file.path(folder, "olist_order_reviews_dataset.csv"),
  stringsAsFactors = FALSE
)

# Membuat daftar dataset
daftar_data <- list(
  Orders = orders,
  Customers = customers,
  Order_Items = order_items,
  Products = products,
  Order_Reviews = order_reviews
)

# Membuat data dictionary
data_dictionary <- do.call(
  rbind,
  lapply(names(daftar_data), function(nama) {
    
    data.frame(
      Dataset = nama,
      Nama_Variabel = names(daftar_data[[nama]]),
      Tipe_Data = sapply(
        daftar_data[[nama]],
        function(x) class(x)[1]
      )
    )
    
  })
)

# Menampilkan hasil data dictionary
cat("HASIL DATA DICTIONARY\n")

print(data_dictionary, row.names = FALSE)



# B. PEMERIKSAAN STRUKTUR DATA

# Struktur data
str(orders)
str(customers)
str(order_items)
str(products)
str(order_reviews)


# Jumlah baris dan kolom
dim(orders)
dim(customers)
dim(order_items)
dim(products)
dim(order_reviews)


# Jumlah missing values setiap variabel
colSums(is.na(orders))
colSums(is.na(customers))
colSums(is.na(order_items))
colSums(is.na(products))
colSums(is.na(order_reviews))


# Jumlah baris duplikat secara keseluruhan
sum(duplicated(orders))
sum(duplicated(customers))
sum(duplicated(order_items))
sum(duplicated(products))
sum(duplicated(order_reviews))





# C. PENYESUAIAN FORMAT VARIABEL

# Mengubah format variabel tanggal
orders$order_purchase_timestamp <- as.POSIXct(
  orders$order_purchase_timestamp,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

orders$order_approved_at <- as.POSIXct(
  orders$order_approved_at,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

orders$order_delivered_carrier_date <- as.POSIXct(
  orders$order_delivered_carrier_date,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

orders$order_delivered_customer_date <- as.POSIXct(
  orders$order_delivered_customer_date,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

orders$order_estimated_delivery_date <- as.POSIXct(
  orders$order_estimated_delivery_date,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)


# Memeriksa tipe data setelah penyesuaian
class(orders$order_purchase_timestamp)
class(orders$order_approved_at)
class(orders$order_delivered_carrier_date)
class(orders$order_delivered_customer_date)
class(orders$order_estimated_delivery_date)


# Memeriksa missing values setelah penyesuaian
colSums(is.na(orders))










# D. PENANGANAN DATA TIDAK LENGKAP DAN CLEANING


# Menghitung jumlah data sebelum cleaning
jumlah_sebelum <- nrow(orders)

# Memilih data dengan tanggal yang lengkap
orders_clean <- orders[
  !is.na(orders$order_purchase_timestamp) &
    !is.na(orders$order_delivered_customer_date) &
    !is.na(orders$order_estimated_delivery_date),
]

# Menghitung jumlah data setelah cleaning
jumlah_sesudah <- nrow(orders_clean)

# Menghitung jumlah data yang tidak disertakan
jumlah_dihapus <- jumlah_sebelum - jumlah_sesudah

# Menampilkan hasil cleaning
cat("Jumlah data sebelum cleaning:", jumlah_sebelum, "\n")
cat("Jumlah data setelah cleaning:", jumlah_sesudah, "\n")
cat("Jumlah data yang tidak disertakan:", jumlah_dihapus, "\n")



# E. RINGKASAN HASIL DATA CLEANING


# Membuat tabel ringkasan hasil cleaning
ringkasan_cleaning <- data.frame(
  Keterangan = c(
    "Jumlah data sebelum cleaning",
    "Jumlah data setelah cleaning",
    "Jumlah data yang tidak disertakan"
  ),
  Jumlah = c(
    jumlah_sebelum,
    jumlah_sesudah,
    jumlah_dihapus
  )
)

# Menampilkan tabel ringkasan
print(ringkasan_cleaning, row.names = FALSE)






# A. ANALISIS KETERLAMBATAN PENGIRIMAN

# Menghitung lama pengiriman dalam hari
orders_clean$delivery_duration <- as.numeric(
  difftime(
    orders_clean$order_delivered_customer_date,
    orders_clean$order_purchase_timestamp,
    units = "days"
  )
)

# Mengelompokkan status pengiriman
orders_clean$delivery_status <- ifelse(
  as.Date(orders_clean$order_delivered_customer_date) >
    as.Date(orders_clean$order_estimated_delivery_date),
  "Terlambat",
  "Tepat Waktu"
)

# Menghitung jumlah pesanan setiap status
jumlah_status <- table(
  factor(
    orders_clean$delivery_status,
    levels = c("Tepat Waktu", "Terlambat")
  )
)

#  Menghitung persentase setiap status
persentase_status <- prop.table(jumlah_status) * 100

# Membuat tabel hasil analisis
hasil_keterlambatan <- data.frame(
  Status = names(jumlah_status),
  Jumlah_Pesanan = as.numeric(jumlah_status),
  Persentase = round(as.numeric(persentase_status), 2)
)

# Menampilkan ringkasan lama pengiriman
summary(orders_clean$delivery_duration)

# Menampilkan tabel hasil analisis
print(hasil_keterlambatan, row.names = FALSE)

# Membuat grafik status pengiriman
barplot(
  jumlah_status,
  main = "Jumlah Pesanan Berdasarkan Status Pengiriman",
  xlab = "Status Pengiriman",
  ylab = "Jumlah Pesanan",
  col = c("skyblue", "tomato"),
  border = "white"
)


# B. KETERLAMBATAN BERDASARKAN WILAYAH

# Menggabungkan data pesanan dan pelanggan
data_wilayah <- merge(
  orders_clean,
  customers,
  by = "customer_id"
)

# Memanggil package dplyr
library(dplyr)

# Menghitung keterlambatan setiap wilayah
hasil_wilayah <- data_wilayah %>%
  group_by(customer_state) %>%
  summarise(
    Jumlah_Pesanan = n(),
    Pesanan_Terlambat = sum(delivery_status == "Terlambat"),
    Persentase_Terlambat = round(
      mean(delivery_status == "Terlambat") * 100, 2
    ),
    .groups = "drop"
  )

# Mengurutkan berdasarkan persentase tertinggi
hasil_wilayah <- hasil_wilayah %>%
  arrange(desc(Persentase_Terlambat))

# Menampilkan tabel hasil analisis
tabel_wilayah <- hasil_wilayah[, c(
  "customer_state",
  "Jumlah_Pesanan",
  "Pesanan_Terlambat",
  "Persentase_Terlambat"
)]

print(tabel_wilayah, n = 27, width = Inf)

# Membuat grafik persentase keterlambatan
barplot(
  hasil_wilayah$Persentase_Terlambat,
  names.arg = hasil_wilayah$customer_state,
  main = "Persentase Keterlambatan Berdasarkan Wilayah",
  xlab = "Wilayah Pelanggan",
  ylab = "Persentase Keterlambatan (%)",
  col = "hotpink",
  border = "white",
  las = 2,
  cex.names = 0.7
)


# C. ANALISIS KETERLAMBATAN BERDASARKAN KATEGORI PRODUK

# Menggabungkan data pesanan dengan data barang
data_produk <- merge(
  orders_clean,
  order_items,
  by = "order_id"
)

# Menggabungkan dengan data produk
data_produk <- merge(
  data_produk,
  products,
  by = "product_id"
)

# Memilih data dengan kategori produk yang tersedia
data_produk <- subset(
  data_produk,
  !is.na(product_category_name) &
    product_category_name != ""
)

# Menghindari penghitungan berulang pada pesanan
data_produk_unik <- unique(
  data_produk[, c(
    "order_id",
    "product_category_name",
    "delivery_status"
  )]
)

# Menghitung jumlah pesanan dan keterlambatan setiap kategori
hasil_kategori <- data_produk_unik %>%
  group_by(product_category_name) %>%
  summarise(
    Jumlah_Pesanan = n_distinct(order_id),
    Pesanan_Terlambat = sum(delivery_status == "Terlambat"),
    Persentase_Terlambat = round(
      mean(delivery_status == "Terlambat") * 100, 2
    ),
    .groups = "drop"
  )

# Mengurutkan kategori berdasarkan persentase keterlambatan
hasil_kategori <- hasil_kategori %>%
  arrange(desc(Persentase_Terlambat))

# Mengambil sepuluh kategori dengan persentase tertinggi
hasil_kategori_10 <- head(hasil_kategori, 10)

# Menampilkan tabel hasil analisis
print(hasil_kategori_10, row.names = FALSE)

# Membuat grafik 

nama_kategori <- strwrap(
  rev(hasil_kategori_10$product_category_name),
  width = 20
)

label_kategori <- sapply(
  nama_kategori,
  paste,
  collapse = "\n"
)

par(mar = c(5, 10, 4, 2))

barplot(
  rev(hasil_kategori_10$Persentase_Terlambat),
  names.arg = label_kategori,
  main = "10 Kategori Produk dengan Keterlambatan Tertinggi",
  xlab = "Persentase Keterlambatan (%)",
  horiz = TRUE,
  col = "pink",
  border = "white",
  las = 1,
  cex.names = 0.8
)

par(mar = c(5, 4, 4, 2))


# D. ANALISIS HUBUNGAN LAMA PENGIRIMAN
#    DENGAN SKOR ULASAN PELANGGAN


# Menggabungkan data pesanan dengan data ulasan
data_ulasan <- merge(
  orders_clean[, c("order_id", "delivery_duration")],
  order_reviews[, c("order_id", "review_score")],
  by = "order_id"
)

# Menghitung rata-rata skor ulasan setiap pesanan
data_ulasan_ringkas <- data_ulasan %>%
  group_by(order_id) %>%
  summarise(
    delivery_duration = first(delivery_duration),
    review_score = mean(review_score, na.rm = TRUE),
    .groups = "drop"
  )

# Memilih data yang memiliki informasi lengkap
data_ulasan_ringkas <- subset(
  data_ulasan_ringkas,
  !is.na(delivery_duration) &
    !is.na(review_score)
)

# Menghitung korelasi Spearman
korelasi_ulasan <- cor.test(
  data_ulasan_ringkas$delivery_duration,
  data_ulasan_ringkas$review_score,
  method = "spearman",
  exact = FALSE
)

# Menampilkan hasil korelasi
print(korelasi_ulasan)

# Membuat diagram pencar
plot(
  data_ulasan_ringkas$delivery_duration,
  data_ulasan_ringkas$review_score,
  main = "Hubungan Lama Pengiriman dengan Skor Ulasan",
  xlab = "Lama Pengiriman (Hari)",
  ylab = "Skor Ulasan Pelanggan",
  pch = 16,
  col = rgb(0.2, 0.5, 0.8, 0.25)
)

# Menambahkan garis tren
lines(
  lowess(
    data_ulasan_ringkas$delivery_duration,
    data_ulasan_ringkas$review_score
  ),
  col = "darkorange",
  lwd = 2
)



