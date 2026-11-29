TRƯỜNG ĐẠI HỌC CÔNG NGHỆ THÔNG TIN – ĐHQG-HCM
KHOA HỆ THỐNG THÔNG TIN

ĐỒ ÁN MÔN HỌC: PHÂN TÍCH DỮ LIỆU KINH DOANH (IS403.R11)
NHÓM 8 | HỌC KỲ 1 – NĂM HỌC 2026–2027

1. THÔNG TIN ĐỀ TÀI

Tên đề tài: Đánh giá các mô hình học máy và GPBoost có xét phụ thuộc không gian - thời gian trong dự đoán rủi ro vỡ nợ khoản vay thế chấp.
Ngày báo cáo: 01/12/2026.

Danh sách thành viên:
STT  MSSV      Họ và tên
1    24521808  Bùi Phan Giáng Trân
2    24520971  Trần Thị Phương Linh
3    24520137  Vũ Lê Minh Anh
4    24521681  Huỳnh Nguyễn Hoàng Thịnh
5    24521662  Nguyễn Bá Thiên

2. NỘI DUNG HỒ SƠ

Nhom8.zip
├── Nhom8_Slides.pdf     : Slide báo cáo đồ án.
├── Source_Code_HTML/   : Mã nguồn thực nghiệm định dạng HTML.
└── README.txt          : Thông tin đề tài và hướng dẫn xem hồ sơ.

Mã nguồn thực nghiệm được tổ chức theo bốn giai đoạn:
- 1_data_set: Tiền xử lý và xây dựng dữ liệu.
- 2_hyperparameter_tuning: Tinh chỉnh siêu tham số.
- 3_training_and_prediction: Huấn luyện và dự đoán.
- 4_evaluation: Đánh giá và so sánh mô hình.

3. PHẠM VI THỰC NGHIỆM

Dữ liệu chính: Freddie Mac Single-Family Loan-Level Dataset (Annual Sample). Dữ liệu được xây dựng theo các thời điểm quan sát hằng năm từ 2011 đến 2022. Biến mục tiêu là sự kiện khoản vay lần đầu đạt mức quá hạn từ 90 ngày trở lên (mã delinquency dạng số >= 03) trong 12 tháng tiếp theo, theo quy tắc xác định nhãn của nhóm.

Thực nghiệm sử dụng cửa sổ huấn luyện mở rộng (expanding window), với các năm kiểm tra từ 2017 đến 2022. Sáu phương pháp được đánh giá gồm Logistic Regression, GPBoost Spatial, GPBoost Spatio-temporal, LightGBM, Support Vector Classification (SVC) và Random Forest.

Các độ đo đánh giá chính: ROC-AUC, H-measure, Log Loss, Brier Score và Expected Calibration Error (ECE). Kết quả được tổng hợp theo từng năm kiểm tra và trung bình của sáu năm.

4. HƯỚNG DẪN XEM HỒ SƠ VÀ MÃ NGUỒN

Giải nén Nhom8.zip, mở slide báo cáo bằng trình đọc PDF và mở các tệp HTML bằng trình duyệt web. Các tệp HTML cho phép xem mã nguồn mà không cần cài đặt R hoặc chạy lại thực nghiệm.

Mã nguồn R và cấu trúc dự án được lưu tại:
https://github.com/IS403-NHOM8/Mortgage-Risk

Để tái lập thực nghiệm, sử dụng mã nguồn R, dữ liệu đầu vào, siêu tham số và các thư viện tương ứng với từng mô hình. Quy trình xử lý dữ liệu và từ điển thuộc tính được trình bày trong thư mục 1_data_set của repository.

5. NGUỒN THAM KHẢO VÀ DỮ LIỆU

Bài báo tham khảo:
https://www.sciencedirect.com/science/article/pii/S0377221725008598

Mã nguồn tham khảo – SpaceTimeML:
https://github.com/pkuendig/SpaceTimeML

Nguồn dữ liệu – Freddie Mac:
https://www.freddiemac.com/research/datasets/sf-loanlevel-dataset
