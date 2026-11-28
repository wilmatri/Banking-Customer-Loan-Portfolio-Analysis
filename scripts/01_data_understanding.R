
# ==========================================
# 1. MEMBERSIHKAN TAMPILAN ENVIRONMENT
# ==========================================

rm(list = ls())


# ==========================================
# 2. MEMANGGIL PACKAGE
# ==========================================

library(tidyverse)
library(janitor)
library(lubridate)


# ==========================================
# 3. MEMBACA DATASET
# ==========================================

accounts <- read_csv("data/accounts.csv")
branches <- read_csv("data/branches.csv")
cards <- read_csv("data/cards.csv")
customers <- read_csv("data/customers.csv")
loans <- read_csv("data/loans.csv")
merchants <- read_csv("data/merchants.csv")


# ==========================================
# 4. MELIHAT STRUKTUR DATA PELANGGAN
# ==========================================

# 4.1 Melihat 6 baris pertama
head(customers)

# 4.2 Melihat struktur kolom dan tipe data
glimpse(customers)

# 4.3 Melihat ringkasan statistik
summary(customers)


# ==========================================
# 5. MEMERIKSA KUALITAS DATA PELANGGAN
# ==========================================

# 5.1 Memeriksa jumlah missing values
colSums(is.na(customers))

# 5.2 Memeriksa jumlah baris duplikat
sum(duplicated(customers))

# 5.3 Memeriksa ID pelanggan yang duplikat
sum(duplicated(customers$customer_id))

# 5.4 Memeriksa rentang credit score
range(customers$credit_score, na.rm = TRUE)

# 5.5 Memeriksa rentang tanggal pendaftaran
range(customers$created_at, na.rm = TRUE)


# ==========================================
# 6. MELIHAT STRUKTUR DATA SELURUH DATASET
# ==========================================

# 6.1 Struktur data rekening
glimpse(accounts)

# 6.2 Struktur data cabang
glimpse(branches)

# 6.3 Struktur data kartu
glimpse(cards)

# 6.4 Struktur data pinjaman
glimpse(loans)

# 6.5 Struktur data merchant
glimpse(merchants)


# ==========================================
# 7. MEMERIKSA KUALITAS DATA SELURUH DATASET
# ==========================================

# 7.1 Memeriksa missing values pada accounts
colSums(is.na(accounts))

# 7.2 Memeriksa missing values pada branches
colSums(is.na(branches))

# 7.3 Memeriksa missing values pada cards
colSums(is.na(cards))

# 7.4 Memeriksa missing values pada loans
colSums(is.na(loans))

# 7.5 Memeriksa missing values pada merchants
colSums(is.na(merchants))

# 7.6 Memeriksa duplikasi baris setiap dataset
sum(duplicated(accounts))
sum(duplicated(branches))
sum(duplicated(cards))
sum(duplicated(loans))
sum(duplicated(merchants))

# 7.7 Memeriksa duplikasi ID utama
sum(duplicated(accounts$account_id))
sum(duplicated(branches$branch_id))
sum(duplicated(cards$card_id))
sum(duplicated(loans$loan_id))
sum(duplicated(merchants$merchant_id))


# ==========================================
# 8. MEMERIKSA HUBUNGAN ANTAR DATASET
# ==========================================

# 8.1 Memeriksa customer_id pada accounts
# apakah ditemukan di dataset customers
nrow(anti_join(accounts, customers, by = "customer_id"))

# 8.2 Memeriksa customer_id pada loans
# apakah ditemukan di dataset customers
nrow(anti_join(loans, customers, by = "customer_id"))

# 8.3 Memeriksa account_id pada cards
# apakah ditemukan di dataset accounts
nrow(anti_join(cards, accounts, by = "account_id"))


# ==========================================
# 9. MEMERIKSA DISTRIBUSI NILAI NUMERIK
# ==========================================

# 9.1 Ringkasan credit score pelanggan
summary(customers$credit_score)

# 9.2 Ringkasan saldo rekening
summary(accounts$balance_usd)

# 9.3 Ringkasan jumlah pinjaman
summary(loans$loan_amount)

# 9.4 Ringkasan suku bunga pinjaman
summary(loans$interest_rate)

# 9.5 Memeriksa nilai negatif pada saldo rekening
sum(accounts$balance_usd < 0, na.rm = TRUE)

# 9.6 Memeriksa nilai negatif pada jumlah pinjaman
sum(loans$loan_amount < 0, na.rm = TRUE)

# 9.7 Memeriksa nilai negatif pada suku bunga
sum(loans$interest_rate < 0, na.rm = TRUE)


# ==========================================
# 10. MEMERIKSA KATEGORI DATA
# ==========================================

# 10.1 Distribusi jenis rekening
accounts %>%
  count(account_type, sort = TRUE)

# 10.2 Distribusi jenis kartu
cards %>%
  count(card_type, sort = TRUE)

# 10.3 Memeriksa kategori kota pelanggan
customers %>%
  count(city, sort = TRUE) %>%
  head(10)

# 10.4 Memeriksa kategori kota merchant
merchants %>%
  count(city, sort = TRUE) %>%
  head(10)


# ==========================================
# 11. MEMBUAT RINGKASAN DATA UTAMA
# ==========================================

# 11.1 Menghitung jumlah pelanggan
total_customers <- nrow(customers)

# 11.2 Menghitung jumlah rekening
total_accounts <- nrow(accounts)

# 11.3 Menghitung jumlah kartu
total_cards <- nrow(cards)

# 11.4 Menghitung jumlah pinjaman
total_loans <- nrow(loans)

# 11.5 Membuat tabel ringkasan
data_summary <- tibble(
  category = c(
    "Customers",
    "Accounts",
    "Cards",
    "Loans"
  ),
  total = c(
    total_customers,
    total_accounts,
    total_cards,
    total_loans
  )
)

# 11.6 Menampilkan ringkasan
data_summary


# ==========================================
# 12. ANALISIS SALDO BERDASARKAN JENIS REKENING
# ==========================================

# 12.1 Menghitung jumlah rekening berdasarkan jenisnya
accounts %>%
  count(account_type, sort = TRUE)

# 12.2 Menghitung rata-rata saldo setiap jenis rekening
account_analysis <- accounts %>%
  group_by(account_type) %>%
  summarise(
    total_accounts = n(),
    average_balance = mean(balance_usd),
    median_balance = median(balance_usd),
    total_balance = sum(balance_usd),
    .groups = "drop"
  )

# 12.3 Menampilkan hasil analisis
account_analysis


# ==========================================
# 13. VISUALISASI RATA-RATA SALDO REKENING
# ==========================================

# 13.1 Membuat grafik rata-rata saldo
ggplot(account_analysis,
       aes(x = account_type, y = average_balance,
           fill = account_type)) +
  
  geom_col(width = 0.6) +
  
  labs(
    title = "Average Balance by Account Type",
    subtitle = "Comparison of average account balance",
    x = "Account Type",
    y = "Average Balance (USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )


# ==========================================
# 14. ANALISIS PORTOFOLIO PINJAMAN
# ==========================================

# 14.1 Membuat ringkasan data pinjaman
loan_analysis <- loans %>%
  summarise(
    total_loans = n(),
    average_loan = mean(loan_amount),
    median_loan = median(loan_amount),
    total_loan_amount = sum(loan_amount),
    average_interest_rate = mean(interest_rate)
  )

# 14.2 Menampilkan hasil analisis
loan_analysis


# ==========================================
# 15. VISUALISASI DISTRIBUSI JUMLAH PINJAMAN
# ==========================================

# 15.1 Membuat histogram jumlah pinjaman
ggplot(loans, aes(x = loan_amount)) +
  
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  
  labs(
    title = "Distribution of Loan Amount",
    subtitle = "Distribution of loan amounts across all records",
    x = "Loan Amount (USD)",
    y = "Number of Loans"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )


# ==========================================
# 16. VISUALISASI DISTRIBUSI SUKU BUNGA
# ==========================================

# 16.1 Membuat histogram suku bunga
ggplot(loans, aes(x = interest_rate)) +
  
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  
  labs(
    title = "Distribution of Loan Interest Rates",
    subtitle = "Distribution of interest rates across all loans",
    x = "Interest Rate (%)",
    y = "Number of Loans"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )


# ==========================================
# 17. ANALISIS HUBUNGAN JUMLAH PINJAMAN DAN SUKU BUNGA
# ==========================================

# 17.1 Menghitung korelasi
loan_correlation <- cor(
  loans$loan_amount,
  loans$interest_rate
)

# 17.2 Menampilkan nilai korelasi
loan_correlation

# 17.3 Membuat scatter plot
ggplot(loans, aes(x = loan_amount, y = interest_rate)) +
  
  geom_point(
    alpha = 0.3,
    color = "steelblue"
  ) +
  
  labs(
    title = "Relationship Between Loan Amount and Interest Rate",
    subtitle = "Correlation between loan amount and interest rate",
    x = "Loan Amount (USD)",
    y = "Interest Rate (%)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 18. ANALISIS KATEGORI CREDIT SCORE PELANGGAN
# ==========================================

# 18.1 Membuat kategori credit score
customers <- customers %>%
  mutate(
    credit_category = case_when(
      credit_score < 580 ~ "Poor",
      credit_score < 670 ~ "Fair",
      credit_score < 740 ~ "Good",
      credit_score < 800 ~ "Very Good",
      TRUE ~ "Excellent"
    )
  )

# 18.2 Menghitung jumlah pelanggan setiap kategori
credit_analysis <- customers %>%
  count(credit_category, sort = TRUE)

# 18.3 Menampilkan hasil analisis
credit_analysis

# ==========================================
# 19. VISUALISASI KATEGORI CREDIT SCORE
# ==========================================

# 19.1 Membuat grafik jumlah pelanggan
ggplot(credit_analysis,
       aes(x = reorder(credit_category, -n),
           y = n,
           fill = credit_category)) +
  
  geom_col(width = 0.6) +
  
  labs(
    title = "Customer Distribution by Credit Score",
    subtitle = "Number of customers in each credit score category",
    x = "Credit Score Category",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 20. ANALISIS PINJAMAN BERDASARKAN CREDIT SCORE
# ==========================================

# 20.1 Menggabungkan data pelanggan dan pinjaman
customer_loans <- customers %>%
  inner_join(loans, by = "customer_id")

# 20.2 Menghitung ringkasan pinjaman berdasarkan kategori credit score
credit_loan_analysis <- customer_loans %>%
  group_by(credit_category) %>%
  summarise(
    total_loans = n(),
    average_loan = mean(loan_amount),
    median_loan = median(loan_amount),
    average_interest_rate = mean(interest_rate),
    .groups = "drop"
  )

# 20.3 Menampilkan hasil analisis
credit_loan_analysis

# ==========================================
# 21. VISUALISASI RATA-RATA PINJAMAN BERDASARKAN CREDIT SCORE
# ==========================================

# 21.1 Membuat grafik dengan label angka
ggplot(credit_loan_analysis,
       aes(x = reorder(credit_category, average_loan),
           y = average_loan,
           fill = credit_category)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = scales::comma(round(average_loan))),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.10))
  ) +
  
  labs(
    title = "Average Loan Amount by Credit Score",
    subtitle = "Comparison of average loan amount across customer categories",
    x = "Credit Score Category",
    y = "Average Loan Amount (USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 22. ANALISIS JUMLAH REKENING PER PELANGGAN
# ==========================================

# 22.1 Menghitung jumlah rekening setiap pelanggan
customer_accounts <- accounts %>%
  group_by(customer_id) %>%
  summarise(
    total_accounts = n(),
    total_balance = sum(balance_usd),
    average_balance = mean(balance_usd),
    .groups = "drop"
  )

# 22.2 Menghitung distribusi jumlah rekening
account_distribution <- customer_accounts %>%
  count(total_accounts, sort = TRUE)

# 22.3 Menampilkan distribusi jumlah rekening
account_distribution

# 22.4 Melihat ringkasan jumlah rekening per pelanggan
summary(customer_accounts$total_accounts)

# ==========================================
# 23. VISUALISASI DISTRIBUSI JUMLAH REKENING PER PELANGGAN
# ==========================================

# 23.1 Membuat grafik jumlah rekening
ggplot(account_distribution,
       aes(x = factor(total_accounts),
           y = n)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.6
  ) +
  
  geom_text(
    aes(label = scales::comma(n)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  labs(
    title = "Customer Distribution by Number of Accounts",
    subtitle = "Number of customers based on account ownership",
    x = "Number of Accounts",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 24. MEMERIKSA PELANGGAN TANPA REKENING
# ==========================================

# 24.1 Mengidentifikasi pelanggan tanpa rekening
customers_without_account <- customers %>%
  anti_join(accounts, by = "customer_id")

# 24.2 Menghitung jumlah pelanggan tanpa rekening
total_customers_without_account <- nrow(
  customers_without_account
)

# 24.3 Menghitung persentase pelanggan tanpa rekening
percentage_without_account <-
  total_customers_without_account / nrow(customers) * 100

# 24.4 Menampilkan hasil
total_customers_without_account
percentage_without_account

# ==========================================
# 25. VISUALISASI STATUS KEPEMILIKAN REKENING
# ==========================================

# 25.1 Menghitung pelanggan dengan rekening
total_customers_with_account <- nrow(
  semi_join(customers, accounts, by = "customer_id")
)

# 25.2 Membuat tabel status rekening
customer_account_status <- tibble(
  account_status = c(
    "With Account",
    "Without Account"
  ),
  total_customers = c(
    total_customers_with_account,
    total_customers_without_account
  )
)

# ==========================================
# 25. VISUALISASI STATUS KEPEMILIKAN REKENING
# ==========================================

# 25.1 Menghitung pelanggan dengan rekening
total_customers_with_account <- nrow(
  semi_join(customers, accounts, by = "customer_id")
)

# 25.2 Membuat tabel status rekening
customer_account_status <- tibble(
  account_status = c(
    "With Account",
    "Without Account"
  ),
  total_customers = c(
    total_customers_with_account,
    total_customers_without_account
  )
)

# 25.3 Membuat grafik status rekening
ggplot(customer_account_status,
       aes(x = account_status, y = total_customers,
           fill = account_status)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = scales::comma(total_customers)),
    vjust = -0.5,
    size = 4
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  labs(
    title = "Customer Account Ownership Status",
    subtitle = "Customers with and without associated accounts",
    x = "Account Status",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 26. ANALISIS JUMLAH KARTU PER REKENING
# ==========================================

# 26.1 Menghitung jumlah kartu setiap rekening
account_cards <- cards %>%
  group_by(account_id) %>%
  summarise(
    total_cards = n(),
    .groups = "drop"
  )

# 26.2 Menghitung distribusi jumlah kartu
card_distribution <- account_cards %>%
  count(total_cards, sort = TRUE)

# 26.3 Menampilkan distribusi jumlah kartu
card_distribution

# 26.4 Melihat ringkasan jumlah kartu per rekening
summary(account_cards$total_cards)

# ==========================================
# 27. VISUALISASI DISTRIBUSI JUMLAH KARTU
# ==========================================

# 27.1 Membuat grafik jumlah kartu per rekening
ggplot(card_distribution,
       aes(x = factor(total_cards), y = n)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.6
  ) +
  
  geom_text(
    aes(label = scales::comma(n)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  labs(
    title = "Account Distribution by Number of Cards",
    subtitle = "Number of accounts based on card ownership",
    x = "Number of Cards",
    y = "Number of Accounts"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 28. ANALISIS DISTRIBUSI JENIS KARTU
# ==========================================

# 28.1 Menghitung jumlah setiap jenis kartu
card_type_analysis <- cards %>%
  count(card_type, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

# 28.2 Menampilkan hasil analisis
card_type_analysis

# ==========================================
# 29. VISUALISASI DISTRIBUSI JENIS KARTU
# ==========================================

ggplot(card_type_analysis,
       aes(x = card_type, y = n, fill = card_type)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = paste0(
      scales::comma(n),
      "\n(",
      round(percentage, 1),
      "%)"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Card Distribution by Card Type",
    subtitle = "Comparison of Debit and Credit Cards",
    x = "Card Type",
    y = "Number of Cards"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 30. ANALISIS JUMLAH PINJAMAN BERDASARKAN CREDIT SCORE
# ==========================================

# 30.1 Menghitung jumlah pinjaman setiap kategori
loan_by_credit_category <- customer_loans %>%
  group_by(credit_category) %>%
  summarise(
    total_loans = n(),
    total_loan_amount = sum(loan_amount),
    average_loan = mean(loan_amount),
    .groups = "drop"
  ) %>%
  arrange(desc(total_loans))

# 30.2 Menghitung persentase jumlah pinjaman
loan_by_credit_category <- loan_by_credit_category %>%
  mutate(
    percentage = total_loans / sum(total_loans) * 100
  )

# 30.3 Menampilkan hasil analisis
loan_by_credit_category

# ==========================================
# 31. VISUALISASI JUMLAH PINJAMAN BERDASARKAN CREDIT SCORE
# ==========================================

ggplot(loan_by_credit_category,
       aes(x = reorder(credit_category, -total_loans),
           y = total_loans,
           fill = credit_category)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = paste0(
      scales::comma(total_loans),
      "\n(",
      round(percentage, 2),
      "%)"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Number of Loans by Credit Score Category",
    subtitle = "Distribution of loans across customer credit categories",
    x = "Credit Score Category",
    y = "Number of Loans"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 32. ANALISIS TOTAL NILAI PINJAMAN BERDASARKAN CREDIT SCORE
# ==========================================

# 32.1 Menghitung total nilai pinjaman setiap kategori
loan_amount_by_credit <- customer_loans %>%
  group_by(credit_category) %>%
  summarise(
    total_loan_amount = sum(loan_amount),
    average_loan_amount = mean(loan_amount),
    .groups = "drop"
  ) %>%
  arrange(desc(total_loan_amount))

# 32.2 Menghitung persentase total nilai pinjaman
loan_amount_by_credit <- loan_amount_by_credit %>%
  mutate(
    percentage = total_loan_amount / sum(total_loan_amount) * 100
  )

# 32.3 Menampilkan hasil analisis
loan_amount_by_credit 

# ==========================================
# 33. VISUALISASI TOTAL NILAI PINJAMAN BERDASARKAN CREDIT SCORE
# ==========================================

ggplot(loan_amount_by_credit,
       aes(x = reorder(credit_category, -total_loan_amount),
           y = total_loan_amount,
           fill = credit_category)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = paste0(
      "$",
      scales::comma(round(total_loan_amount / 1000000, 1)),
      "M"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = "M"
    ),
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Total Loan Amount by Credit Score Category",
    subtitle = "Total loan value across customer credit categories",
    x = "Credit Score Category",
    y = "Total Loan Amount (Million USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 34. ANALISIS RATA-RATA BUNGA PINJAMAN BERDASARKAN CREDIT SCORE
# ==========================================

# 34.1 Menghitung rata-rata bunga setiap kategori
interest_by_credit <- customer_loans %>%
  group_by(credit_category) %>%
  summarise(
    average_interest_rate = mean(interest_rate),
    median_interest_rate = median(interest_rate),
    .groups = "drop"
  ) %>%
  arrange(desc(average_interest_rate))

# 34.2 Menampilkan hasil analisis
interest_by_credit

# ==========================================
# 36. ANALISIS SALDO REKENING BERDASARKAN JENIS REKENING
# ==========================================

# 36.1 Menghitung statistik saldo setiap jenis rekening
balance_by_account_type <- accounts %>%
  group_by(account_type) %>%
  summarise(
    total_accounts = n(),
    minimum_balance = min(balance_usd),
    maximum_balance = max(balance_usd),
    average_balance = mean(balance_usd),
    median_balance = median(balance_usd),
    total_balance = sum(balance_usd),
    .groups = "drop"
  )

# 36.2 Menampilkan hasil analisis
balance_by_account_type
# ==========================================
# 36.3 MENAMPILKAN SELURUH STATISTIK SALDO
# ==========================================

print(balance_by_account_type, width = Inf)


# ==========================================
# 37. VISUALISASI RATA-RATA SALDO BERDASARKAN JENIS REKENING
# ==========================================

ggplot(balance_by_account_type,
       aes(x = reorder(account_type, average_balance),
           y = average_balance,
           fill = account_type)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = paste0(
      "$",
      scales::comma(round(average_balance))
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  labs(
    title = "Average Account Balance by Account Type",
    subtitle = "Comparison of average balance across account types",
    x = "Account Type",
    y = "Average Balance (USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 38. VISUALISASI TOTAL SALDO BERDASARKAN JENIS REKENING
# ==========================================

ggplot(balance_by_account_type,
       aes(x = reorder(account_type, total_balance),
           y = total_balance,
           fill = account_type)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = paste0(
      "$",
      scales::comma(round(total_balance / 1000000, 1)),
      "M"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = "M"
    ),
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  labs(
    title = "Total Account Balance by Account Type",
    subtitle = "Comparison of total balance across account types",
    x = "Account Type",
    y = "Total Balance (Million USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )
# ==========================================
# 39. ANALISIS DISTRIBUSI SALDO REKENING
# ==========================================

# 39.1 Mengelompokkan saldo rekening
accounts <- accounts %>%
  mutate(
    balance_category = case_when(
      balance_usd < 50000 ~ "Low Balance",
      balance_usd < 100000 ~ "Medium Balance",
      balance_usd < 150000 ~ "High Balance",
      TRUE ~ "Very High Balance"
    )
  )

# 39.2 Menghitung jumlah rekening setiap kategori
balance_distribution <- accounts %>%
  count(balance_category, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

# 39.3 Menampilkan hasil distribusi saldo
balance_distribution

# ==========================================
# 40. VISUALISASI DISTRIBUSI SALDO REKENING
# ==========================================

ggplot(balance_distribution,
       aes(x = reorder(balance_category, -n),
           y = n,
           fill = balance_category)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = paste0(
      scales::comma(n),
      "\n(",
      round(percentage, 1),
      "%)"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Account Distribution by Balance Category",
    subtitle = "Distribution of accounts based on balance ranges",
    x = "Balance Category",
    y = "Number of Accounts"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 41. ANALISIS DISTRIBUSI CREDIT SCORE NASABAH
# ==========================================

# 41.1 Menghitung jumlah nasabah setiap kategori
credit_score_distribution <- customers %>%
  count(credit_category, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

# 41.2 Menampilkan hasil analisis
credit_score_distribution

# ==========================================
# 42. VISUALISASI DISTRIBUSI CREDIT SCORE
# ==========================================

ggplot(credit_score_distribution,
       aes(x = reorder(credit_category, -n),
           y = n,
           fill = credit_category)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = paste0(
      scales::comma(n),
      "\n(",
      round(percentage, 2),
      "%)"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Customer Distribution by Credit Score Category",
    subtitle = "Distribution of customers across credit score categories",
    x = "Credit Score Category",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 43. ANALISIS CREDIT SCORE BERDASARKAN JENIS REKENING
# ==========================================

# 43.1 Menggabungkan data nasabah dan rekening
customer_account_analysis <- accounts %>%
  inner_join(customers, by = "customer_id")

# ==========================================
# 43.2 MENGHITUNG CREDIT SCORE PER NASABAH
# ==========================================

customer_account_unique <- customer_account_analysis %>%
  distinct(customer_id, account_type, .keep_all = TRUE)

# ==========================================
# 43.3 MENGHITUNG RATA-RATA CREDIT SCORE
# ==========================================

credit_by_account_type <- customer_account_unique %>%
  group_by(account_type) %>%
  summarise(
    total_customers = n(),
    average_credit_score = mean(credit_score),
    median_credit_score = median(credit_score),
    .groups = "drop"
  )

# ==========================================
# 43.4 MENAMPILKAN HASIL ANALISIS
# ==========================================

print(credit_by_account_type, width = Inf)

# ==========================================
# 44. VISUALISASI CREDIT SCORE BERDASARKAN JENIS REKENING
# ==========================================

ggplot(credit_by_account_type,
       aes(x = reorder(account_type, average_credit_score),
           y = average_credit_score,
           fill = account_type)) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = round(average_credit_score, 1)),
    vjust = -0.5,
    size = 4
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Average Credit Score by Account Type",
    subtitle = "Comparison of customer credit scores across account types",
    x = "Account Type",
    y = "Average Credit Score"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 45. ANALISIS JUMLAH REKENING BERDASARKAN JENIS REKENING
# ==========================================

# 45.1 Menghitung jumlah rekening
account_type_distribution <- accounts %>%
  count(account_type, sort = TRUE)

# 45.2 Menghitung persentase
account_type_distribution <- account_type_distribution %>%
  mutate(
    percentage = n / sum(n) * 100
  )

# 45.3 Menampilkan hasil analisis
print(account_type_distribution, width = Inf)

# Membersihkan objek grafik sebelumnya
graphics.off()
# ==========================================
# 46. VISUALISASI DISTRIBUSI JENIS REKENING
# ==========================================

ggplot(account_type_distribution,
       aes(x = reorder(account_type, -n),
           y = n,
           fill = account_type)) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = paste0(
      scales::comma(n),
      "\n(",
      round(percentage, 1),
      "%)"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Account Distribution by Account Type",
    subtitle = "Distribution of Checking, Savings, and Business Accounts",
    x = "Account Type",
    y = "Number of Accounts"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 47. ANALISIS RATA-RATA JUMLAH REKENING PER NASABAH
# ==========================================

# 47.1 Menghitung jumlah rekening setiap nasabah
accounts_per_customer <- accounts %>%
  group_by(customer_id) %>%
  summarise(
    total_accounts = n(),
    .groups = "drop"
  )

# 47.2 Menghitung statistik jumlah rekening
account_customer_summary <- accounts_per_customer %>%
  summarise(
    total_customers = n(),
    average_accounts = mean(total_accounts),
    median_accounts = median(total_accounts),
    minimum_accounts = min(total_accounts),
    maximum_accounts = max(total_accounts)
  )

# 47.3 Menampilkan hasil analisis
print(account_customer_summary, width = Inf)

# ==========================================
# 48. VISUALISASI RATA-RATA JUMLAH REKENING PER NASABAH
# ==========================================

ggplot(accounts_per_customer,
       aes(x = factor(total_accounts))) +
  
  geom_bar(
    fill = "steelblue",
    width = 0.6
  ) +
  
  geom_text(
    stat = "count",
    aes(label = after_stat(scales::comma(count))),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  labs(
    title = "Customer Distribution by Number of Accounts",
    subtitle = "Number of accounts owned by each customer",
    x = "Number of Accounts",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 49. ANALISIS TOTAL SALDO BERDASARKAN NASABAH
# ==========================================

# 49.1 Menghitung total saldo setiap nasabah
balance_per_customer <- accounts %>%
  group_by(customer_id) %>%
  summarise(
    total_balance = sum(balance_usd),
    total_accounts = n(),
    .groups = "drop"
  )

# 49.2 Menghitung statistik total saldo
customer_balance_summary <- balance_per_customer %>%
  summarise(
    total_customers = n(),
    average_balance = mean(total_balance),
    median_balance = median(total_balance),
    minimum_balance = min(total_balance),
    maximum_balance = max(total_balance)
  )

# 49.3 Menampilkan hasil analisis
print(customer_balance_summary, width = Inf)

# ==========================================
# 50. VISUALISASI DISTRIBUSI TOTAL SALDO NASABAH
# ==========================================

ggplot(balance_per_customer,
       aes(x = total_balance)) +
  
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  
  stat_bin(
    bins = 30,
    geom = "text",
    aes(label = after_stat(count)),
    vjust = -0.5,
    size = 3
  ) +
  
  scale_x_continuous(
    labels = scales::label_number(
      scale = 1e-3,
      suffix = "K"
    )
  ) +
  
  labs(
    title = "Distribution of Total Customer Balances",
    subtitle = "Distribution of combined account balances per customer",
    x = "Total Balance (Thousand USD)",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 51. ANALISIS KATEGORI TOTAL SALDO NASABAH
# ==========================================

customer_balance_category <- balance_per_customer %>%
  mutate(
    balance_category = case_when(
      total_balance < 50000 ~ "Low Balance",
      total_balance < 100000 ~ "Medium Balance",
      total_balance < 200000 ~ "High Balance",
      TRUE ~ "Very High Balance"
    )
  )

customer_balance_distribution <- customer_balance_category %>%
  count(balance_category, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(customer_balance_distribution, width = Inf)

# ==========================================
# 52. VISUALISASI DISTRIBUSI KATEGORI TOTAL SALDO NASABAH
# ==========================================

ggplot(customer_balance_distribution,
       aes(x = reorder(balance_category, -n),
           y = n)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = scales::comma(n)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Customer Distribution by Total Balance Category",
    subtitle = "Number of customers in each total balance category",
    x = "Total Balance Category",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 15, hjust = 1)
  )

# ==========================================
# 53. ANALISIS REKENING BERDASARKAN KATEGORI KREDIT
# ==========================================

customer_financial_profile <- customer_balance_category %>%
  inner_join(
    customers %>% select(customer_id, credit_category),
    by = "customer_id"
  ) %>%
  group_by(credit_category) %>%
  summarise(
    total_customers = n(),
    average_accounts = mean(total_accounts),
    average_total_balance = mean(total_balance),
    median_total_balance = median(total_balance),
    .groups = "drop"
  ) %>%
  arrange(desc(average_total_balance))

print(customer_financial_profile, width = Inf)


# ==========================================
# 54. VISUALISASI RATA-RATA SALDO BERDASARKAN KATEGORI KREDIT
# ==========================================

ggplot(customer_financial_profile,
       aes(x = reorder(credit_category, -average_total_balance),
           y = average_total_balance)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = scales::comma(round(average_total_balance, 0))),
    vjust = -0.5,
    size = 3
  ) +
  
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-3,
      suffix = "K"
    )
  ) +
  
  labs(
    title = "Average Total Customer Balance by Credit Category",
    subtitle = "Average combined account balance for each credit category",
    x = "Credit Category",
    y = "Average Total Balance (Thousand USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 55. ANALISIS TOTAL PINJAMAN PER NASABAH
# ==========================================

loan_per_customer <- loans %>%
  group_by(customer_id) %>%
  summarise(
    total_loans = n(),
    total_loan_amount = sum(loan_amount),
    average_loan_amount = mean(loan_amount),
    .groups = "drop"
  )

loan_customer_summary <- loan_per_customer %>%
  summarise(
    total_customers = n(),
    average_loans = mean(total_loans),
    median_loans = median(total_loans),
    maximum_loans = max(total_loans),
    average_total_loan = mean(total_loan_amount),
    median_total_loan = median(total_loan_amount)
  )

print(loan_customer_summary, width = Inf)
# ==========================================
# 56. VISUALISASI DISTRIBUSI JUMLAH PINJAMAN PER NASABAH
# ==========================================

loan_count_distribution <- loan_per_customer %>%
  count(total_loans, sort = TRUE)

ggplot(loan_count_distribution,
       aes(x = factor(total_loans), y = n)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = scales::comma(n)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Distribution of Loans per Customer",
    subtitle = "Number of customers by number of loans",
    x = "Number of Loans",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 57. ANALISIS KATEGORI JUMLAH PINJAMAN PER NASABAH
# ==========================================

# 57.1 Mengelompokkan jumlah pinjaman
loan_customer_category <- loan_per_customer %>%
  mutate(
    loan_category = case_when(
      total_loans == 1 ~ "1 Loan",
      total_loans == 2 ~ "2 Loans",
      total_loans <= 4 ~ "3-4 Loans",
      TRUE ~ "5+ Loans"
    )
  )

# 57.2 Menghitung distribusi kategori pinjaman
loan_category_distribution <- loan_customer_category %>%
  count(loan_category, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

# 57.3 Menampilkan hasil analisis
print(loan_category_distribution, width = Inf)

# ==========================================
# 58. VISUALISASI KATEGORI JUMLAH PINJAMAN PER NASABAH
# ==========================================

ggplot(loan_category_distribution,
       aes(x = reorder(loan_category, -n), y = n)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = paste0(
      scales::comma(n),
      "\n(",
      round(percentage, 2),
      "%)"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.18))
  ) +
  
  labs(
    title = "Customer Distribution by Loan Category",
    subtitle = "Number of loans held by each customer",
    x = "Loan Category",
    y = "Number of Customers"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 59. ANALISIS TOTAL NILAI PINJAMAN BERDASARKAN KATEGORI
# ==========================================

loan_amount_by_category <- loan_customer_category %>%
  group_by(loan_category) %>%
  summarise(
    total_customers = n(),
    total_loan_amount = sum(total_loan_amount),
    average_loan_amount = mean(total_loan_amount),
    .groups = "drop"
  ) %>%
  arrange(desc(total_loan_amount)) %>%
  mutate(
    percentage = total_loan_amount / sum(total_loan_amount) * 100
  )

print(loan_amount_by_category, width = Inf)

# ==========================================
# 60. VISUALISASI TOTAL NILAI PINJAMAN BERDASARKAN KATEGORI
# ==========================================

ggplot(loan_amount_by_category,
       aes(x = reorder(loan_category, -total_loan_amount),
           y = total_loan_amount)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = paste0(
      "$",
      scales::comma(round(total_loan_amount / 1000000, 1)),
      "M"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = "M"
    ),
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Total Loan Amount by Loan Category",
    subtitle = "Comparison of total loan portfolio across customer categories",
    x = "Loan Category",
    y = "Total Loan Amount (Million USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 61. ANALISIS SUKU BUNGA BERDASARKAN KATEGORI JUMLAH PINJAMAN
# ==========================================

loan_interest_detail <- loans %>%
  inner_join(
    loan_customer_category %>%
      select(customer_id, loan_category),
    by = "customer_id"
  )

interest_by_loan_category <- loan_interest_detail %>%
  group_by(loan_category) %>%
  summarise(
    total_loans = n(),
    average_interest_rate = mean(interest_rate),
    median_interest_rate = median(interest_rate),
    .groups = "drop"
  ) %>%
  arrange(desc(average_interest_rate))

print(interest_by_loan_category, width = Inf)

# ==========================================
# 62. VISUALISASI RATA-RATA SUKU BUNGA BERDASARKAN KATEGORI PINJAMAN
# ==========================================

ggplot(interest_by_loan_category,
       aes(x = reorder(loan_category, -average_interest_rate),
           y = average_interest_rate)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = paste0(round(average_interest_rate, 2), "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Average Interest Rate by Loan Category",
    subtitle = "Comparison of average interest rates across customer loan categories",
    x = "Loan Category",
    y = "Average Interest Rate (%)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 63. ANALISIS TOTAL PINJAMAN PER KATEGORI JUMLAH PINJAMAN
# ==========================================

loan_value_by_category <- loan_customer_category %>%
  group_by(loan_category) %>%
  summarise(
    total_customers = n(),
    total_loan_amount = sum(total_loan_amount),
    average_total_loan = mean(total_loan_amount),
    .groups = "drop"
  ) %>%
  arrange(desc(total_loan_amount)) %>%
  mutate(
    percentage = total_loan_amount / sum(total_loan_amount) * 100
  )

print(loan_value_by_category, width = Inf)

# ==========================================
# 64. VISUALISASI TOTAL NILAI PINJAMAN PER KATEGORI
# ==========================================

ggplot(loan_value_by_category,
       aes(x = reorder(loan_category, -total_loan_amount),
           y = total_loan_amount)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = paste0(
      "$",
      scales::comma(round(total_loan_amount / 1000000, 1)),
      "M"
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = "M"
    ),
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Total Loan Portfolio by Loan Category",
    subtitle = "Contribution of each customer loan category",
    x = "Loan Category",
    y = "Total Loan Amount (Million USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 65. RATA-RATA TOTAL PINJAMAN PER NASABAH BERDASARKAN KATEGORI
# ==========================================

average_loan_by_category <- loan_customer_category %>%
  group_by(loan_category) %>%
  summarise(
    total_customers = n(),
    average_total_loan = mean(total_loan_amount),
    median_total_loan = median(total_loan_amount),
    total_loan_amount = sum(total_loan_amount),
    .groups = "drop"
  ) %>%
  arrange(desc(average_total_loan))

print(average_loan_by_category, width = Inf)

# ==========================================
# 66. VISUALISASI RATA-RATA TOTAL PINJAMAN PER NASABAH
# ==========================================

ggplot(average_loan_by_category,
       aes(x = reorder(loan_category, -average_total_loan),
           y = average_total_loan)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = paste0(
      "$",
      scales::comma(round(average_total_loan))
    )),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    labels = scales::label_dollar(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Average Total Loan per Customer by Loan Category",
    subtitle = "Average cumulative loan amount for each customer category",
    x = "Loan Category",
    y = "Average Total Loan (USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 67. DISTRIBUSI PINJAMAN BERDASARKAN KATEGORI SUKU BUNGA
# ==========================================

loan_interest_category <- loans %>%
  mutate(
    interest_category = case_when(
      interest_rate < 5 ~ "Low Interest",
      interest_rate <= 8 ~ "Medium Interest",
      interest_rate <= 12 ~ "High Interest",
      TRUE ~ "Very High Interest"
    )
  )

interest_category_distribution <- loan_interest_category %>%
  count(interest_category, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

print(interest_category_distribution, width = Inf)


# ==========================================
# 68. VISUALISASI DISTRIBUSI PINJAMAN BERDASARKAN KATEGORI SUKU BUNGA
# ==========================================

ggplot(interest_category_distribution,
       aes(x = reorder(interest_category, -n),
           y = n)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = scales::comma(n)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Loan Distribution by Interest Rate Category",
    subtitle = "Number of loans across four interest rate categories",
    x = "Interest Rate Category",
    y = "Number of Loans"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 69. ANALISIS RATA-RATA SUKU BUNGA PER KATEGORI
# ==========================================

interest_rate_summary <- loan_interest_category %>%
  group_by(interest_category) %>%
  summarise(
    total_loans = n(),
    average_interest_rate = mean(interest_rate),
    median_interest_rate = median(interest_rate),
    minimum_interest_rate = min(interest_rate),
    maximum_interest_rate = max(interest_rate),
    .groups = "drop"
  ) %>%
  arrange(desc(average_interest_rate))

print(interest_rate_summary, width = Inf)

# ==========================================
# 70. VISUALISASI RATA-RATA SUKU BUNGA PER KATEGORI
# ==========================================

ggplot(interest_rate_summary,
       aes(x = reorder(interest_category, -average_interest_rate),
           y = average_interest_rate)) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = paste0(round(average_interest_rate, 2), "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Average Interest Rate by Interest Category",
    subtitle = "Comparison of average interest rates across loan groups",
    x = "Interest Rate Category",
    y = "Average Interest Rate (%)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 71. ANALISIS JUMLAH PINJAMAN BERDASARKAN KOTA NASABAH
# ==========================================

loan_by_customer_city <- loans %>%
  inner_join(
    customers %>% select(customer_id, city),
    by = "customer_id"
  ) %>%
  group_by(city) %>%
  summarise(
    total_loans = n(),
    total_loan_amount = sum(loan_amount),
    average_loan_amount = mean(loan_amount),
    .groups = "drop"
  ) %>%
  arrange(desc(total_loans))

print(head(loan_by_customer_city, 10), width = Inf)

# ==========================================
# 72. VISUALISASI 10 KOTA DENGAN JUMLAH PINJAMAN TERBANYAK
# ==========================================

ggplot(
  head(loan_by_customer_city, 10),
  aes(x = reorder(city, total_loans),
      y = total_loans)
) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = scales::comma(total_loans)),
    hjust = -0.3,
    size = 3.2
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Top 10 Cities by Number of Loans",
    subtitle = "Cities with the highest number of customer loans",
    x = "City",
    y = "Total Loans"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 73. ANALISIS TOTAL NILAI PINJAMAN BERDASARKAN KOTA
# ==========================================

loan_amount_by_city <- loans %>%
  inner_join(
    customers %>% select(customer_id, city),
    by = "customer_id"
  ) %>%
  group_by(city) %>%
  summarise(
    total_loans = n(),
    total_loan_amount = sum(loan_amount),
    average_loan_amount = mean(loan_amount),
    .groups = "drop"
  ) %>%
  arrange(desc(total_loan_amount))

print(head(loan_amount_by_city, 10), width = Inf)

# ==========================================
# 74. VISUALISASI 10 KOTA DENGAN TOTAL NILAI PINJAMAN TERBESAR
# ==========================================

ggplot(
  head(loan_amount_by_city, 10),
  aes(x = reorder(city, total_loan_amount),
      y = total_loan_amount)
) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = paste0(
      "$",
      scales::comma(round(total_loan_amount / 1000000, 2)),
      "M"
    )),
    hjust = -0.1,
    size = 3.1
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = "M"
    ),
    expand = expansion(mult = c(0, 0.2))
  ) +
  
  labs(
    title = "Top 10 Cities by Total Loan Amount",
    subtitle = "Cities contributing the highest loan portfolio value",
    x = "City",
    y = "Total Loan Amount (Million USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 75. ANALISIS RATA-RATA PINJAMAN BERDASARKAN KOTA
# ==========================================

average_loan_by_city <- loans %>%
  inner_join(
    customers %>% select(customer_id, city),
    by = "customer_id"
  ) %>%
  group_by(city) %>%
  summarise(
    total_loans = n(),
    average_loan_amount = mean(loan_amount),
    median_loan_amount = median(loan_amount),
    .groups = "drop"
  ) %>%
  filter(total_loans >= 20) %>%
  arrange(desc(average_loan_amount))

print(head(average_loan_by_city, 10), width = Inf)

# ==========================================
# 76. VISUALISASI RATA-RATA PINJAMAN BERDASARKAN KOTA
# ==========================================

ggplot(
  head(average_loan_by_city, 10),
  aes(x = reorder(city, average_loan_amount),
      y = average_loan_amount)
) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = paste0(
      "$",
      scales::comma(round(average_loan_amount))
    )),
    hjust = -0.1,
    size = 3.1
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    labels = scales::label_dollar(),
    expand = expansion(mult = c(0, 0.2))
  ) +
  
  labs(
    title = "Top 10 Cities by Average Loan Amount",
    subtitle = "Only cities with at least 20 loans are included",
    x = "City",
    y = "Average Loan Amount (USD)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold")
  )

# ==========================================
# 77. RINGKASAN KESELURUHAN PORTOFOLIO PINJAMAN
# ==========================================

loan_portfolio_summary <- loans %>%
  summarise(
    total_loans = n(),
    total_customers = n_distinct(customer_id),
    total_loan_amount = sum(loan_amount),
    average_loan_amount = mean(loan_amount),
    median_loan_amount = median(loan_amount),
    minimum_loan_amount = min(loan_amount),
    maximum_loan_amount = max(loan_amount),
    average_interest_rate = mean(interest_rate),
    median_interest_rate = median(interest_rate)
  )

print(loan_portfolio_summary, width = Inf)

# ==========================================
# 78. VISUALISASI RINGKASAN PORTOFOLIO PINJAMAN
# ==========================================

loan_summary_visual <- tibble(
  metric = c(
    "Total Loans",
    "Total Customers",
    "Average Loan Amount",
    "Average Interest Rate"
  ),
  value = c(
    loan_portfolio_summary$total_loans,
    loan_portfolio_summary$total_customers,
    loan_portfolio_summary$average_loan_amount,
    loan_portfolio_summary$average_interest_rate
  ),
  display_value = c(
    scales::comma(loan_portfolio_summary$total_loans),
    scales::comma(loan_portfolio_summary$total_customers),
    paste0("$", scales::comma(round(loan_portfolio_summary$average_loan_amount))),
    paste0(loan_portfolio_summary$average_interest_rate, "%")
  )
)

ggplot(
  loan_summary_visual,
  aes(x = metric, y = value)
) +
  
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  
  geom_text(
    aes(label = display_value),
    vjust = -0.5,
    size = 3.5
  ) +
  
  facet_wrap(
    ~ metric,
    scales = "free_y"
  ) +
  
  labs(
    title = "Banking Loan Portfolio Summary",
    subtitle = "Key indicators of the loan portfolio",
    x = NULL,
    y = "Value"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    strip.text = element_text(face = "bold")
  )

# ==========================================
# 79. MENYIMPAN HASIL ANALISIS KE FILE CSV
# ==========================================

write_csv(
  account_analysis,
  "output/account_analysis.csv"
)

write_csv(
  loan_portfolio_summary,
  "output/loan_portfolio_summary.csv"
)

write_csv(
  interest_category_distribution,
  "output/interest_category_distribution.csv"
)

write_csv(
  loan_amount_by_city,
  "output/loan_amount_by_city.csv"
)

write_csv(
  average_loan_by_city,
  "output/average_loan_by_city.csv"
)

print("All analysis results have been saved successfully.")

# ==========================================
# 80. MENYIMPAN DATASET HASIL PENGOLAHAN
# ==========================================

write_csv(
  customers,
  "output/customers_processed.csv"
)

write_csv(
  accounts,
  "output/accounts_processed.csv"
)

write_csv(
  loan_interest_category,
  "output/loans_processed.csv"
)

write_csv(
  loan_customer_category,
  "output/customer_loan_category.csv"
)


# ==========================================
# 81. MENYIAPKAN FOLDER LAPORAN PORTFOLIO
# ==========================================

dir.create(
  "report/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

print("Portfolio report folder is ready.")
print("All processed datasets have been saved successfully.")

# ==========================================
# 82. MENYIMPAN GRAFIK DISTRIBUSI CREDIT SCORE
# ==========================================

credit_score_plot <- ggplot(
  customers,
  aes(x = credit_category)
) +
  geom_bar(fill = "steelblue") +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.5,
    size = 3.5
  ) +
  labs(
    title = "Customer Credit Score Distribution",
    x = "Credit Score Category",
    y = "Number of Customers"
  ) +
  theme_minimal()

ggsave(
  "report/figures/credit_score_distribution.png",
  plot = credit_score_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# ==========================================
# 83. MENYIMPAN GRAFIK RATA-RATA SALDO REKENING
# ==========================================

balance_plot <- ggplot(
  balance_by_account_type,
  aes(x = account_type, y = average_balance)
) +
  geom_col(fill = "steelblue", width = 0.7) +
  geom_text(
    aes(label = scales::comma(round(average_balance))),
    vjust = -0.5,
    size = 3.5
  ) +
  labs(
    title = "Average Account Balance by Account Type",
    x = "Account Type",
    y = "Average Balance (USD)"
  ) +
  theme_minimal()

ggsave(
  "report/figures/average_balance_by_account_type.png",
  plot = balance_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# ==========================================
# 84. MENYIMPAN 4 GRAFIK PORTFOLIO LAINNYA
# ==========================================

# 84.1 Distribusi jumlah rekening per pelanggan
account_count_plot <- ggplot(
  account_distribution,
  aes(x = factor(total_accounts), y = n)
) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = scales::comma(n)), vjust = -0.5, size = 3) +
  labs(
    title = "Number of Accounts per Customer",
    x = "Number of Accounts",
    y = "Number of Customers"
  ) +
  theme_minimal()

ggsave(
  "report/figures/accounts_per_customer.png",
  account_count_plot,
  width = 8, height = 5, dpi = 300
)

# 84.2 Distribusi jumlah pinjaman per pelanggan
loan_count_plot <- ggplot(
  loan_category_distribution,
  aes(x = loan_category, y = n)
) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = scales::comma(n)), vjust = -0.5, size = 3) +
  labs(
    title = "Loan Distribution by Customer Category",
    x = "Loan Category",
    y = "Number of Customers"
  ) +
  theme_minimal()

ggsave(
  "report/figures/loans_per_customer.png",
  loan_count_plot,
  width = 8, height = 5, dpi = 300
)

# 84.3 Total pinjaman berdasarkan credit score
loan_credit_plot <- ggplot(
  loan_amount_by_credit,
  aes(x = credit_category, y = total_loan_amount / 1000000)
) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = paste0("$", round(total_loan_amount / 1000000), "M")),
    vjust = -0.5,
    size = 3
  ) +
  labs(
    title = "Total Loan Amount by Credit Score Category",
    x = "Credit Score Category",
    y = "Total Loan Amount (Million USD)"
  ) +
  theme_minimal()

ggsave(
  "report/figures/loan_amount_by_credit_score.png",
  loan_credit_plot,
  width = 8, height = 5, dpi = 300
)

# 84.4 Distribusi kategori suku bunga
interest_plot <- ggplot(
  interest_category_distribution,
  aes(x = interest_category, y = n)
) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = scales::comma(n)), vjust = -0.5, size = 3) +
  labs(
    title = "Loan Interest Rate Distribution",
    x = "Interest Rate Category",
    y = "Number of Loans"
  ) +
  theme_minimal()

ggsave(
  "report/figures/interest_rate_distribution.png",
  interest_plot,
  width = 8, height = 5, dpi = 300
)

print("All four portfolio charts have been saved.")

# ==========================================
# 85. MEMBUAT LAPORAN PORTFOLIO
# ==========================================

report_content <- c(
  "<!DOCTYPE html>",
  "<html><head><meta charset='UTF-8'>",
  "<title>Banking Customer & Loan Portfolio Analysis</title>",
  "<style>",
  "body {font-family: Arial; max-width: 950px; margin: 40px auto; line-height: 1.6; color: #333;}",
  "h1, h2 {color: #23476b;}",
  ".subtitle {color: #666;}",
  ".metric {background: #eef3f8; padding: 15px; margin: 10px 0; border-radius: 6px;}",
  "img {width: 85%; display: block; margin: 20px auto 40px;}",
  "hr {margin: 30px 0;}",
  "</style></head><body>",
  
  "<h1>Banking Customer & Loan Portfolio Analysis</h1>",
  "<p class='subtitle'>Customer Profiling, Account Analysis, and Loan Portfolio Insights</p>",
  "<hr>",
  
  "<h2>1. Project Overview</h2>",
  "<p>This project analyzes customer profiles, account characteristics, and loan portfolio data using R and data visualization techniques.</p>",
  "<p><b>Note:</b> The dataset used in this project is simulated sample data and does not represent actual bank customers or transactions.</p>",
  
  "<h2>2. Dataset Overview</h2>",
  "<div class='metric'>Total Customers: 50,000</div>",
  "<div class='metric'>Total Accounts: 75,000</div>",
  "<div class='metric'>Total Cards: 100,000</div>",
  "<div class='metric'>Total Loans: 30,000</div>",
  
  "<h2>3. Loan Portfolio Summary</h2>",
  paste0("<div class='metric'>Total Loan Amount: $", scales::comma(round(loan_portfolio_summary$total_loan_amount)), "</div>"),
  paste0("<div class='metric'>Average Loan Amount: $", scales::comma(round(loan_portfolio_summary$average_loan_amount)), "</div>"),
  paste0("<div class='metric'>Average Interest Rate: ", round(loan_portfolio_summary$average_interest_rate, 2), "%</div>"),
  paste0("<div class='metric'>Customers with Loans: ", scales::comma(loan_portfolio_summary$total_customers), "</div>"),
  
  "<h2>4. Customer Credit Score Distribution</h2>",
  "<img src='figures/credit_score_distribution.png'>",
  
  "<h2>5. Average Account Balance by Account Type</h2>",
  "<img src='figures/average_balance_by_account_type.png'>",
  
  "<h2>6. Number of Accounts per Customer</h2>",
  "<img src='figures/accounts_per_customer.png'>",
  
  "<h2>7. Loan Distribution by Customer Category</h2>",
  "<img src='figures/loans_per_customer.png'>",
  
  "<h2>8. Total Loan Amount by Credit Score Category</h2>",
  "<img src='figures/loan_amount_by_credit_score.png'>",
  
  "<h2>9. Loan Interest Rate Distribution</h2>",
  "<img src='figures/interest_rate_distribution.png'>",
  
  "<h2>10. Conclusion</h2>",
  "<p>The analysis provides an overview of customer credit profiles, account balances, loan distribution, and interest rate characteristics. These findings demonstrate the use of data cleaning, data transformation, exploratory data analysis, aggregation, and visualization in R.</p>",
  
  "<hr>",
  "<p><b>Tools:</b> R, RStudio, tidyverse, ggplot2</p>",
  "<p><b>Project:</b> Banking Customer & Loan Portfolio Analysis</p>",
  "</body></html>"
)

writeLines(
  report_content,
  "report/portfolio_report.html"
)

print("Portfolio report successfully created.")

# ==========================================
# 86. MEMBUAT README PROJECT
# ==========================================

readme_content <- c(
  "# Banking Customer & Loan Portfolio Analysis",
  "",
  "## Project Overview",
  "",
  "This project analyzes banking customer profiles, account characteristics, and loan portfolio data using R.",
  "",
  "The analysis focuses on customer segmentation, account balances, loan distribution, credit scores, and interest rates.",
  "",
  "**Note:** The dataset is simulated sample data and does not represent actual bank records.",
  "",
  "## Dataset",
  "",
  "- Customers: 50,000 records",
  "- Accounts: 75,000 records",
  "- Cards: 100,000 records",
  "- Loans: 30,000 records",
  "- Branches: 500 records",
  "- Merchants: 5,000 records",
  "",
  "## Tools & Technologies",
  "",
  "- R",
  "- RStudio",
  "- tidyverse",
  "- ggplot2",
  "- janitor",
  "- lubridate",
  "",
  "## Analysis Performed",
  "",
  "- Data cleaning and data quality checks",
  "- Exploratory Data Analysis (EDA)",
  "- Customer credit score segmentation",
  "- Account balance analysis",
  "- Loan portfolio analysis",
  "- Interest rate analysis",
  "- Customer-level financial analysis",
  "- Data visualization",
  "",
  "## Key Findings",
  "",
  "- 50,000 customer records were analyzed.",
  "- 75,000 accounts and 100,000 cards were included.",
  "- 30,000 loan records were analyzed.",
  "- Total loan amount reached approximately USD 4.50 billion.",
  "- Average loan amount was approximately USD 150,089.",
  "- Average interest rate was approximately 8.51%.",
  "",
  "## Project Structure",
  "",
  "```text",
  "Banking_Customer_Analysis/",
  "|-- data/",
  "|-- scripts/",
  "|-- output/",
  "|-- report/",
  "|   |-- figures/",
  "|   |-- portfolio_report.html",
  "|-- README.md",
  "```",
  "",
  "## Report",
  "",
  "See `report/portfolio_report.html` for the visual analysis report.",
  "",
  "## Author",
  "",
  "Data Analysis Portfolio Project"
)

writeLines(
  readme_content,
  "README.md"
)

print("README successfully created.")
