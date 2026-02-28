# ==========================================================
# RISET OPERASI LANJUTAN
# KASUS TERINTEGRASI – MITIGASI BENCANA DI NUSA TENGGARA TIMUR (NTT)
# ==========================================================
#
# SKENARIO:
# Terjadi bencana banjir di beberapa wilayah NTT.
# Pemerintah Provinsi NTT harus:
#
# 1) Mendistribusikan logistik dari gudang regional
#    ke kabupaten terdampak.
# 2) Menugaskan tim evakuasi secara optimal.
# 3) Menentukan rute tercepat pengiriman bantuan.
#
# Wilayah:
# Gudang: Kupang, Maumere, Waingapu
# Tujuan: TTU, Belu, TTS, Alor
#
# ==========================================================

# Install package jika belum ada
# install.packages("lpSolve")
# install.packages("igraph")

library(lpSolve)
library(igraph)

# ==========================================================
# BAGIAN 1 — TRANSPORTASI LOGISTIK
# ==========================================================

# Supply (dalam ton)
# Kupang = 60
# Maumere = 40
# Waingapu = 50

supply <- c(60, 40, 50)

# Demand (dalam ton)
# TTU = 30
# Belu = 40
# TTS = 35
# Alor = 45

demand <- c(30, 40, 35, 45)

# Biaya transportasi per ton (juta rupiah)
#             TTU  Belu  TTS  Alor
# Kupang       4     6     8     10
# Maumere      7     5     6      4
# Waingapu     6     8     5      7

cost_transport <- matrix(c(
  4,6,8,10,
  7,5,6,4,
  6,8,5,7
), nrow=3, byrow=TRUE)

# Model LP Transportasi
m <- length(supply)
n <- length(demand)

obj <- as.vector(cost_transport)

A <- matrix(0, m+n, m*n)

for(i in 1:m){
  A[i, ((i-1)*n+1):(i*n)] <- 1
}

for(j in 1:n){
  for(i in 1:m){
    A[m+j, (i-1)*n+j] <- 1
  }
}

rhs <- c(supply, demand)
dir <- rep("=", m+n)

transport_solution <- lp("min", obj, A, dir, rhs)

cat("\n===== HASIL OPTIMASI TRANSPORTASI =====\n")
print(matrix(transport_solution$solution, m, n, byrow=TRUE))
cat("Total Biaya Minimum (Juta):", transport_solution$objval,"\n")

# ==========================================================
# BAGIAN 2 — ASSIGNMENT TIM EVAKUASI
# ==========================================================
#
# 4 Tim Evakuasi:
# Tim A, B, C, D
#
# 4 Wilayah Prioritas:
# TTU, Belu, TTS, Alor
#
# Biaya = Waktu Tempuh (jam)

cost_assignment <- matrix(c(
  6, 4, 8, 7,
  5, 7, 6, 5,
  7, 6, 5, 6,
  8, 5, 7, 4
), nrow=4, byrow=TRUE)

n_assign <- nrow(cost_assignment)

obj2 <- as.vector(cost_assignment)
A2 <- matrix(0, 2*n_assign, n_assign*n_assign)

for(i in 1:n_assign){
  A2[i, ((i-1)*n_assign+1):(i*n_assign)] <- 1
}

for(j in 1:n_assign){
  for(i in 1:n_assign){
    A2[n_assign+j, (i-1)*n_assign+j] <- 1
  }
}

rhs2 <- rep(1, 2*n_assign)
dir2 <- rep("=", 2*n_assign)

assignment_solution <- lp("min", obj2, A2, dir2, rhs2, all.bin=TRUE)

cat("\n===== HASIL OPTIMASI ASSIGNMENT =====\n")
print(matrix(assignment_solution$solution, n_assign, n_assign, byrow=TRUE))
cat("Total Waktu Minimum (Jam):", assignment_solution$objval,"\n")

# ==========================================================
# BAGIAN 3 — SHORTEST PATH PENGIRIMAN
# ==========================================================
#
# Rute antar wilayah utama di NTT
#
# Kupang - TTU = 3
# Kupang - TTS = 2
# TTU - Belu = 4
# TTS - Belu = 6
# TTS - Waingapu = 5
# Belu - Alor = 7
# Waingapu - Alor = 3

edges <- matrix(c(
  "Kupang","TTU",3,
  "Kupang","TTS",2,
  "TTU","Belu",4,
  "TTS","Belu",6,
  "TTS","Waingapu",5,
  "Belu","Alor",7,
  "Waingapu","Alor",3
), ncol=3, byrow=TRUE)

g <- graph_from_data_frame(
  data.frame(
    from=edges[,1],
    to=edges[,2],
    weight=as.numeric(edges[,3])
  ),
  directed=FALSE
)

shortest <- shortest_paths(g, from="Kupang", to="Alor", weights=E(g)$weight)

cat("\n===== RUTE TERPENDEK KUPANG → ALOR =====\n")
print(shortest$vpath[[1]])
cat("Total Jarak Minimum:", distances(g, "Kupang","Alor"),"\n")

# ==========================================================
# AKHIR SCRIPT
# ==========================================================
