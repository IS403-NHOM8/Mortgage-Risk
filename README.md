# Mortgage Default Risk Prediction

**IS403.R11 – Phân tích dữ liệu kinh doanh | Nhóm 8**  
Trường Đại học Công nghệ Thông tin – ĐHQG-HCM · Khoa Hệ thống Thông tin  
Học kỳ 1, năm học 2026–2027

## 1. Giới thiệu

**Đề tài:** Đánh giá các mô hình học máy và GPBoost có xét phụ thuộc không gian - thời gian trong dự đoán rủi ro vỡ nợ khoản vay thế chấp.

Đồ án thực hiện nghiên cứu thực nghiệm dựa trên SpaceTimeML, so sánh khả năng phân biệt rủi ro và hiệu chỉnh xác suất dự báo của sáu mô hình trên dữ liệu khoản vay thế chấp Freddie Mac.

## 2. Dữ liệu và thiết lập thực nghiệm

| Hạng mục | Thiết lập |
| :--- | :--- |
| Nguồn dữ liệu | Freddie Mac Single-Family Loan-Level Dataset (Annual Sample) |
| Thời gian quan sát | 2011–2022 |
| Quy mô | 1.045.126 quan sát loan-year |
| Số quan sát default | 11.132 |
| Biến mục tiêu | Lần đầu đạt mã quá hạn dạng số ≥ 03 trong 12 tháng tiếp theo |
| Phương pháp chia tập | Expanding Window |
| Giai đoạn kiểm tra | 2017–2022 |

Chi tiết thuộc tính và quy trình xây dựng dữ liệu: [Data Dictionary](1_data_set/data_dictionary.md).

## 3. Mô hình và đánh giá

| Mô hình | Mã nguồn huấn luyện và dự đoán |
| :--- | :--- |
| Logistic Regression | [Logistic Regression](3_training_and_prediction/Logistic_regression/) |
| GPBoost Spatial | [GPBoost Spatial](3_training_and_prediction/GPBoost_spatial/) |
| GPBoost Spatio-temporal | [GPBoost Spatio-temporal](3_training_and_prediction/GPBoost_spatio_temporal/) |
| LightGBM | [LightGBM](3_training_and_prediction/LightGBM/) |
| Support Vector Classification (SVC) | [SVC](3_training_and_prediction/SVC/) |
| Random Forest | [Random Forest](3_training_and_prediction/Random_Forest/) |

Các độ đo chính: **ROC-AUC, H-measure, Log Loss, Brier Score và ECE**. Kết quả được đánh giá theo từng năm kiểm tra và tổng hợp trung bình sáu năm.

[Xem bảng kết quả tổng hợp](4_evaluation/results/summary_macro_2017_2022.csv) · [Xem biểu đồ đánh giá](4_evaluation/results/plots/)

## 4. Cấu trúc repository

```text
Mortgage-Risk/
├── 1_data_set/                    # Tiền xử lý và xây dựng dữ liệu
├── 2_hyperparameter_tuning/       # Tinh chỉnh siêu tham số
├── 3_training_and_prediction/     # Huấn luyện và dự đoán
├── 4_evaluation/                  # Đánh giá và so sánh mô hình
│   └── results/                   # Bảng kết quả và biểu đồ
└── README.md
```

Mã nguồn thực nghiệm sử dụng R. Để tái lập kết quả, cần chuẩn bị dữ liệu đầu vào, các thư viện, siêu tham số và hàm hỗ trợ tương ứng. Dữ liệu ZIP gốc không nằm trong phiên bản hiện tại của nhánh main.

## 5. Thành viên nhóm

| STT | MSSV | Họ và tên |
| :---: | :---: | :--- |
| 1 | 24521808 | Bùi Phan Giáng Trân |
| 2 | 24520971 | Trần Thị Phương Linh |
| 3 | 24520137 | Vũ Lê Minh Anh |
| 4 | 24521681 | Huỳnh Nguyễn Hoàng Thịnh |
| 5 | 24521662 | Nguyễn Bá Thiên |

## 6. Tài liệu tham khảo

- [Bài báo nghiên cứu gốc](https://www.sciencedirect.com/science/article/pii/S0377221725008598)
- [SpaceTimeML – Mã nguồn tham khảo](https://github.com/pkuendig/SpaceTimeML)
- [Freddie Mac – Single-Family Loan-Level Dataset](https://www.freddiemac.com/research/datasets/sf-loanlevel-dataset)

---

Đồ án môn học IS403.R11 · Nhóm 8 · UIT · Ngày báo cáo: 01/12/2026
