# TỪ ĐIỂN DỮ LIỆU — MORTGAGE-RISK

**Học phần:** IS403 — Business Data Analytics, Trường Đại học Công nghệ Thông tin, ĐHQG-HCM  
**Đề tài:** Dự đoán xác suất vỡ nợ khoản vay thế chấp  
**Nguồn dữ liệu:** Freddie Mac Single-Family Loan-Level Dataset, Annual Sample (Release 47)  
**Phương pháp tham chiếu:** SpaceTimeML — Kündig và Sigrist.

## 1. Phạm vi và đơn vị quan sát

Nghiên cứu xây dựng dữ liệu dạng loan-year để dự đoán xác suất khoản vay lần đầu đạt trạng thái quá hạn từ ba tháng trở lên trong 12 tháng tiếp theo. Nhóm tái lập có điều chỉnh phương pháp của SpaceTimeML trên dữ liệu mẫu Freddie Mac, không sử dụng toàn bộ quần thể và giai đoạn thực nghiệm của bài báo gốc.

| Hạng mục | Thiết lập thực nghiệm |
|---|---|
| Vintage khoản vay đủ điều kiện | 2010–2021 |
| Archive được cấu hình kiểm tra | `sample_2010.zip` đến `sample_2022.zip`; vintage 2022 chỉ kiểm tra thành phần archive, không đưa khoản vay vào snapshot |
| Thời điểm quan sát | Ngày 01/01 hằng năm, 2011–2022 |
| Giới hạn kỳ performance | `period < 202301`, tức đến hết tháng 12/2022 |
| Đối tượng nghiên cứu | Khoản vay bất động sản single-family (`SF`), lãi suất cố định (`FRM`), kỳ hạn 360 tháng, có tọa độ ZIP3 hợp lệ theo bộ lọc không gian |
| Đơn vị quan sát | Một khoản vay tại một snapshot (loan-year) |
| Khóa duy nhất | (`loan_id`, `date_versioning`) |
| Nhãn | `default` ∈ {0, 1} |
| Khoảng dự báo | 12 tháng, từ ngày snapshot (bao gồm) đến ngày 01/01 năm tiếp theo (không bao gồm) |
| Tổng số quan sát | 1.045.126 loan-year |
| Tổng số default | 11.132 |
| Validation | 2016–2021 |
| Test | 2017–2022 |

Một khoản vay có thể xuất hiện trong nhiều snapshot. Số loan-year không đồng nghĩa với số khoản vay duy nhất.

## 2. Nguồn dữ liệu đầu vào

Các đường dẫn dưới đây tính từ thư mục gốc repository `Mortgage-Risk/`.

| Tệp | Nội dung và mục đích |
|---|---|
| `1_data_set/data/raw/freddie_mac/sample_YYYY.zip` | Annual Sample của Freddie Mac, chứa dữ liệu origination và performance theo vintage |
| `sample_orig_YYYY.txt` | 31 trường; thông tin khoản vay tại thời điểm phát hành |
| `sample_perf_YYYY.txt` hoặc `sample_svcg_YYYY.txt` | 35 trường; lịch sử servicing theo tháng; generator chấp nhận một trong hai tên |
| `1_data_set/data/raw/freddie_mac/ZIP_centroids.csv` | Tọa độ kinh độ, vĩ độ tương ứng ZIP3, từ SpaceTimeML |
| `1_data_set/data/raw/freddie_mac/macro_data.csv` | 9 biến kinh tế vĩ mô, ghép theo bang và năm trước snapshot, từ SpaceTimeML |
| `1_data_set/data/raw/freddie_mac/MORTGAGE30US.csv` | Chuỗi lãi suất thế chấp cố định 30 năm của FRED; dùng tính chênh lệch lãi suất |

Generator kiểm tra số trường trong mỗi dòng raw, khóa khoản vay, khóa khoản vay–tháng, định dạng ngày và tính duy nhất của bảng ghép. Dữ liệu performance được đọc theo khối 25.000 dòng.

## 3. Quy trình xây dựng dữ liệu

### 3.1. Điều kiện chọn khoản vay

1. Lọc origination theo `property_type = SF`, `amortization_type = FRM`, `loan_term = 360`.
2. Trích ZIP3 từ ba ký tự đầu của postal code, ghép với bảng centroid. Giữ tọa độ thỏa `-125 < X_centroid < -66`, `24 < Y_centroid < 50` và ZIP3 khác `001`. Khoản vay không ghép được centroid bị loại. Đây là bộ lọc xấp xỉ vùng Hoa Kỳ lục địa.
3. Giữ các khoản vay có ít nhất một bản ghi performance với `loan_age` từ 0 đến 3 tháng và trường `modified` là chuỗi rỗng.
4. Xác định tháng bắt đầu khoản vay bằng tháng thanh toán đầu tiên trừ một tháng. Ngày kết thúc được xác định bằng ngày sớm nhất có thông tin giữa default, zero balance và maturity.
5. Tại snapshot năm T, khoản vay phải bắt đầu trước snapshot và chưa kết thúc trước snapshot. Lấy bản ghi performance gần nhất trước snapshot; nếu không có, sử dụng ngày bắt đầu, dư nợ và lãi suất gốc. Loại quan sát có thông tin gần nhất cũ hơn sáu tháng.
6. Tính các đặc trưng tại snapshot, ghép dữ liệu kinh tế vĩ mô theo bang và năm T−1; tạo nhãn cho khoảng dự báo năm T.

### 3.2. Định nghĩa nhãn và kiểm duyệt dữ liệu

`date_default` là tháng đầu tiên có `current_loan_delinquency_status` dạng số với giá trị ≥ 3. Các mã phi số `RA`, `XX` không được chuyển thành trạng thái default hay current.

Với snapshot T, nhãn gốc bằng 1 nếu `date_default` thuộc khoảng `[T, T + 1 năm)`; bằng 0 nếu không có sự kiện như vậy. Generator giữ nguyên nhãn gốc của các quan sát được chấp nhận, đồng thời kiểm tra khả năng quan sát nhãn:

| Trạng thái | Quy tắc xử lý |
|---|---|
| `positive` | Có default trong khoảng dự báo; giữ nhãn 1 nếu không mâu thuẫn trình tự sự kiện |
| `negative_observed` | Không có default, không kết thúc trong kỳ và có performance đến ít nhất tháng 12 của năm dự báo |
| `negative_after_exit` | Không có default trong kỳ; có zero balance hoặc maturity trong kỳ |
| `uncertain_negative` | Không đủ theo dõi để xác nhận nhãn 0 hoặc có mâu thuẫn trình tự sự kiện; loại |
| `conflicting_positive` | Default xảy ra sau zero balance và thuộc trường hợp mâu thuẫn được generator xác định; loại |
| `ambiguous_same_month` | Default và zero balance cùng tháng trong khoảng dự báo; giữ nhãn 03+ và ghi audit |

Các sự kiện `RA` được ghi nhận và kiểm tra trình tự với default/zero balance. `RA` không tự động trở thành default và không trực tiếp được dùng làm ngày kết thúc khoản vay. Audit ghi nhận khoảng trống reporting; điều kiện negative quan sát đến tháng 12 không đồng nghĩa với yêu cầu đủ cả 12 báo cáo tháng.

`default = 0` vì vậy chỉ thể hiện không ghi nhận sự kiện default theo định nghĩa và quy tắc chọn mẫu của nghiên cứu; không khẳng định khoản vay hoàn toàn không có khó khăn tài chính.

## 4. Từ điển dữ liệu đầu ra

`loan_year_master.csv` có 29 cột: `loan_id`, `default` và 27 cột của `X`. Bảng dưới đây liệt kê theo đúng thứ tự xuất của generator. Kiểu dữ liệu được mô tả theo cấu trúc RDS; CSV lưu dưới dạng văn bản và kiểu được xác định khi đọc.

| STT | Thuộc tính | Kiểu | Định nghĩa / đơn vị / mã hóa |
|---:|---|---|---|
| 1 | `loan_id` | character | Mã khoản vay từ `loan_number`; định danh, không phải predictor |
| 2 | `default` | integer | Nhãn nhị phân 0/1 theo mục 3.2 |
| 3 | `X_centroid` | numeric | Kinh độ centroid của ZIP3, đơn vị độ |
| 4 | `Y_centroid` | numeric | Vĩ độ centroid của ZIP3, đơn vị độ |
| 5 | `credit_score` | numeric | Điểm tín dụng tại origination; mã 9999 chuyển thành NA |
| 6 | `occupancy` | character | `P`: nhà ở chính; `S`: nhà ở thứ hai; `I`: bất động sản đầu tư; mã khác chuyển thành NA |
| 7 | `nr_units` | character | Số đơn vị nhà, mã `1`–`4`; giá trị ngoài miền chuyển thành NA |
| 8 | `loan_purpose` | character | `P`: mua nhà; `C`: tái cấp vốn có rút tiền; `N`: tái cấp vốn không rút tiền; mã khác chuyển thành NA |
| 9 | `first_time_homebuyer` | character | `1`: người mua nhà lần đầu (raw Y); `0`: không (raw N); mã khác chuyển thành NA |
| 10 | `MSA` | character | `1`: trường MSA gốc có giá trị; `0`: trường gốc rỗng hoặc thiếu; không phải mã MSA đầy đủ hay chỉ báo đô thị/nông thôn đã được xác minh |
| 11 | `insurance_percent` | numeric | Tỷ lệ bảo hiểm khoản vay tại origination, %; 999 → NA |
| 12 | `original_dept_to_income` | numeric | Tỷ lệ nợ trên thu nhập ban đầu (DTI), %; 999 → NA; giữ nguyên tên cột của mã nguồn |
| 13 | `original_combined_loan_to_value` | numeric | Tỷ lệ tổng dư nợ có bảo đảm trên giá trị bất động sản tại origination (CLTV), %; 999 → NA |
| 14 | `original_upb` | numeric | Dư nợ gốc tại origination, USD |
| 15 | `number_of_borrowers` | character | `1`: một người vay; `2`: từ hai người vay trở lên; 99 → NA trước khi gộp |
| 16 | `date_versioning` | Date | Ngày snapshot 01/01, dùng chia tập theo thời gian và làm chỉ số thời gian khi mô hình yêu cầu |
| 17 | `current_loan_to_value` | numeric | Dư nợ tại snapshot chia cho giá trị bất động sản ước tính tại origination, nhân 100; % |
| 18 | `ir_spread` | numeric | Lãi suất khoản vay tại bản ghi trước snapshot trừ lãi suất FRED gần nhất trước snapshot; điểm phần trăm |
| 19 | `n_months` | integer | Số tháng theo chỉ số tháng từ ngày bắt đầu khoản vay đến snapshot, trừ 1 theo công thức generator |
| 20 | `current_upb` | numeric | Dư nợ gốc chưa thanh toán tại bản ghi gần nhất trước snapshot, USD; fallback dư nợ gốc nếu không có bản ghi |
| 21 | `gdp_growth` | numeric | Tăng trưởng GDP |
| 22 | `ln_income_per_capita` | numeric | Log thu nhập bình quân đầu người |
| 23 | `ln_expenditures_per_capita` | numeric | Log chi tiêu bình quân đầu người |
| 24 | `unemployment_rate` | numeric | Tỷ lệ thất nghiệp |
| 25 | `hpi_growth` | numeric | Tăng trưởng chỉ số giá nhà (HPI) |
| 26 | `gdp_construction_growth` | numeric | Tăng trưởng GDP ngành xây dựng |
| 27 | `gross_operating_surplus_growth` | numeric | Tăng trưởng thặng dư hoạt động gộp |
| 28 | `inflation_rate` | numeric | Tỷ lệ lạm phát |
| 29 | `DJIA_growth` | numeric | Tăng trưởng chỉ số Dow Jones Industrial Average |

Chín biến kinh tế vĩ mô được giữ nguyên giá trị và thang đo của `macro_data.csv`; generator không tính lại growth, không lấy log lần nữa và không đổi đơn vị. Dữ liệu được ghép theo `property_state` với `state_short` của năm T−1. Các biến này là dữ liệu lịch sử hồi cứu, không khẳng định đã sử dụng bản công bố có sẵn tại đúng ngày snapshot.

### 4.1. Công thức đặc trưng dẫn xuất

- `original_value = 100 × original_upb / original_loan_to_value`.
- `current_loan_to_value = 100 × current_upb / original_value`.
- `ir_spread = current_interest_rate − MORTGAGE30US`, với mức FRED cuối cùng có ngày trước snapshot.
- `n_months = month_index(snapshot) − month_index(loan_start) − 1`, với `month_index(d) = year(d) × 12 + month(d)`.

`original_loan_to_value` là trường raw thứ 12 trong origination, không phải CLTV. Trường này và `original_value` chỉ được sử dụng trung gian để tính current LTV; không được xuất riêng trong master hoặc RDS. Current LTV không được điều chỉnh giá trị nhà theo HPI. Giá trị bất động sản không hữu hạn hoặc không dương được chuyển thành NA; current LTV không hữu hạn cũng chuyển thành NA.

### 4.2. Dữ liệu thiếu và vai trò thuộc tính

| Nhóm | Quy tắc |
|---|---|
| Điểm tín dụng | 9999 → NA |
| Insurance, DTI, original CLTV, original LTV | 999 → NA |
| Số đơn vị nhà, số người vay | 99 → NA; kiểm tra miền số đơn vị nhà; gộp số người vay ≥ 2 thành 2 |
| Occupancy, loan purpose, first-time homebuyer | Chỉ giữ các mã hợp lệ đã mô tả tại mục 4 |
| Dữ liệu số raw | Chuỗi rỗng → NA; chuẩn hóa về số theo generator |

Trong RDS, sáu biến phân loại `occupancy`, `nr_units`, `loan_purpose`, `first_time_homebuyer`, `MSA`, `number_of_borrowers` có kiểu `character`, không phải `factor`. `loan_id` là định danh; `default` là nhãn; `date_versioning` là chỉ số thời gian. `current_upb` được giữ để mô tả dư nợ và hỗ trợ phân tích. Logistic Regression và GPBoost Spatial loại `current_upb` khỏi tập predictor trực tiếp; cách sử dụng trường này ở các mô hình khác phải căn cứ vào script huấn luyện tương ứng. Khi loại `date_versioning` và `current_upb`, 25 thuộc tính cơ sở còn lại gồm 19 thuộc tính số và 6 thuộc tính phân loại.

Generator không thực hiện imputation. Việc xử lý NA, mã hóa và chuẩn hóa phải được fit trên tập huấn luyện của từng lần chia dữ liệu, sau đó áp dụng cho validation/test. `DTI_missing`, nếu sử dụng, là thuộc tính dẫn xuất tại bước mô hình hóa, không phải cột có sẵn trong dữ liệu xuất của generator. Số cột ma trận thiết kế sau mã hóa có thể khác giữa mô hình và năm.

## 5. Cấu trúc tệp dữ liệu

Tất cả đầu ra của generator nằm trong `1_data_set/data/processed/freddie_mac/`.

| Tệp | Nội dung |
|---|---|
| `loan_year_master.csv` | Dữ liệu dạng bảng gồm 1.045.126 dòng và 29 cột, đầy đủ snapshot 2011–2022 |
| `data_window_2011.rds` … `data_window_2022.rds` | 12 cửa sổ dữ liệu tích lũy; file năm T chứa toàn bộ quan sát từ 2011 đến T |
| `generator_snapshot_audit.csv` | Thống kê chọn mẫu, nhãn, reporting và ghép macro theo cặp vintage–snapshot |
| `generator_exit_reason_audit.csv` | Thống kê zero balance, nguyên nhân kết thúc và quan hệ với RA/default theo vintage |
| `generator_exceptions.csv` | Các trường hợp RA, nhãn hoặc trình tự sự kiện cần truy vết; chỉ xuất khi có trường hợp ngoại lệ |

### 5.1. Cấu trúc RDS

| Thành phần | Kiểu | Nội dung |
|---|---|---|
| `Y` | integer vector | Nhãn 0/1 theo từng loan-year |
| `X` | data.frame | 27 cột, tương ứng các cột 3–29 của master |
| `ID` | character vector | Mã khoản vay theo đúng thứ tự quan sát của X/Y |
| `AUX` | list | Metadata của cửa sổ dữ liệu, không phải ma trận predictor |

`AUX` bao gồm `snapshot_year`, `cumulative`, `vintage_min`, `vintage_max_eligible`, `vintage_max_archive_checked`, `label_definition`, `label_horizon_months`, `data_mode`, `ambiguous_same_month_policy`, `conflicting_positive_policy`, `imputation`, `censoring_policy`, `reporting_cutoff`, `retrospective_macro`. Metadata xác định cửa sổ, quy tắc nhãn, kiểm duyệt, giới hạn báo cáo và chính sách tiền xử lý; không chứa vector LTV gốc.

Các quan sát được sắp xếp theo năm snapshot tăng dần, rồi theo `loan_id` trong từng snapshot. `nrow(X) = length(Y) = length(ID)`. Vì các cửa sổ đã tích lũy, không ghép nối tất cả RDS để tạo tập dữ liệu chung; điều này sẽ lặp lại quan sát của các năm trước.

## 6. Quy mô dữ liệu và thống kê kiểm tra

| Snapshot | Loan-year | Default | Default rate (%) | Số dòng RDS tích lũy |
|---:|---:|---:|---:|---:|
| 2011 | 20.397 | 106 | 0.5197 | 20.397 |
| 2012 | 38.200 | 285 | 0.7461 | 58.597 |
| 2013 | 50.413 | 329 | 0.6526 | 109.010 |
| 2014 | 64.296 | 355 | 0.5521 | 173.306 |
| 2015 | 81.697 | 413 | 0.5055 | 255.003 |
| 2016 | 93.689 | 411 | 0.4387 | 348.692 |
| 2017 | 102.388 | 605 | 0.5909 | 451.080 |
| 2018 | 115.269 | 531 | 0.4607 | 566.349 |
| 2019 | 130.286 | 574 | 0.4406 | 696.635 |
| 2020 | 136.744 | 5.888 | 4.3059 | 833.379 |
| 2021 | 111.591 | 1.044 | 0.9356 | 944.970 |
| 2022 | 100.156 | 591 | 0.5901 | 1.045.126 |
| **Tổng** | **1.045.126** | **11.132** | **1.0651** | **1.045.126** |

Tập Test 2017–2022 gồm **696.434 loan-year**, **9.233 default**, tỷ lệ default gộp **1.3258%**. Năm 2020 có tỷ lệ default cao nhất trong giai đoạn quan sát (4,3059%), thể hiện sự thay đổi đáng kể của phân bố nhãn.

### 6.1. Kết quả audit của generator

| Chỉ tiêu | Giá trị |
|---|---:|
| Số cặp vintage–snapshot có trong audit | 78 |
| Quan sát active trước kiểm tra freshness (tổng theo audit) | 1.045.126 |
| Quan sát bị loại vì thông tin stale | 0 |
| Negative có theo dõi đến cuối kỳ (`negative_observed`) | 871.169 |
| Negative sau khi khoản vay kết thúc (`negative_after_exit`) | 162.825 |
| Negative không chắc chắn bị loại | 0 |
| Positive mâu thuẫn bị loại | 0 |
| Trường hợp mâu thuẫn có RA bị loại | 0 |
| Default và zero balance cùng tháng được giữ | 150 |
| Sự kiện RA trong khoảng dự báo (đếm theo loan-year) | 117 |
| Quan sát được giữ có khoảng trống reporting | 1 |
| Quan sát không ghép được khóa bang–năm macro | 0 |

Các số liệu được tổng hợp từ `generator_snapshot_audit.csv` của nhóm. Các số 0 phản ánh kết quả của audit trên mẫu hiện tại, không có nghĩa các quy tắc loại trừ là không cần thiết. Không ghép được khóa macro bằng 0 cũng không đồng nghĩa mọi giá trị macro đều không thiếu. Số lượng RA trong bảng là số lần được ghi nhận theo vintage–snapshot, không phải số khoản vay RA duy nhất.

## 7. Giao thức thực nghiệm theo thời gian

Nghiên cứu sử dụng expanding window. Với năm Test T, tập huấn luyện khi tuning gồm các năm 2011 đến T−2; validation là T−1. Sau khi chọn siêu tham số, huấn luyện cuối cùng sử dụng 2011 đến T−1 và dự báo năm T. Logistic Regression không có giai đoạn tìm kiếm lưới siêu tham số.

| Test | Inner train | Validation | Final train | Số dòng final train | Số dòng Test |
|---:|---|---:|---|---:|---:|
| 2017 | 2011–2015 | 2016 | 2011–2016 | 348.692 | 102.388 |
| 2018 | 2011–2016 | 2017 | 2011–2017 | 451.080 | 115.269 |
| 2019 | 2011–2017 | 2018 | 2011–2018 | 566.349 | 130.286 |
| 2020 | 2011–2018 | 2019 | 2011–2019 | 696.635 | 136.744 |
| 2021 | 2011–2019 | 2020 | 2011–2020 | 833.379 | 111.591 |
| 2022 | 2011–2020 | 2021 | 2011–2021 | 944.970 | 100.156 |

Các số dòng final train là quy mô tham chiếu của cửa sổ dữ liệu trước bước tiền xử lý riêng của mô hình. Không sử dụng random split trên các dòng loan-year. Khi tuning có thể đọc `data_window_(T-1).rds`; khi huấn luyện cuối cùng có thể đọc `data_window_T.rds`. Đọc cửa sổ tích lũy 2022 rồi lọc theo năm cũng cho cùng tập quan sát nếu giữ đúng thứ tự và khóa dữ liệu.

Sáu mô hình của thực nghiệm chính gồm Logistic Regression, GPBoost Spatial, GPBoost Spatio-temporal, LightGBM, SVC và Random Forest. Đánh giá sử dụng cùng tập Test Freddie Mac 2017–2022. Năm độ đo chính theo bài báo là ROC-AUC, H-measure, Log Loss, Brier Score và ECE; kết quả tổng hợp sử dụng trung bình số học các độ đo theo sáu năm. PR-AUC là độ đo bổ sung. Phạm vi thực nghiệm không bao gồm mô phỏng tổn thất danh mục.

Kết quả đánh giá đã đối chiếu được khóa khoản vay ở Logistic Regression, LightGBM, SVC và Random Forest; hai GPBoost được đối chiếu theo thứ tự dòng và thông tin bổ trợ, cần xác nhận thứ tự từ quy trình huấn luyện do prediction không chứa định danh khoản vay trực tiếp. Việc khớp tập Test không tự chứng minh các mô hình có cùng tập đặc trưng, cách tiền xử lý hoặc nguồn tuning; các thiết lập này được xác định theo mã nguồn thực nghiệm của từng mô hình.

## 8. Tài liệu và nguồn đối chiếu

- [Freddie Mac — Single-Family Loan-Level Dataset](https://www.freddiemac.com/research/datasets/sf-loanlevel-dataset).
- [SpaceTimeML — mã nguồn phương pháp tham chiếu](https://github.com/pkuendig/SpaceTimeML).
- [SpaceTimeML — dữ liệu phụ trợ](https://github.com/pkuendig/SpaceTimeML/tree/main/1_data_set/data).
- [FRED — 30-Year Fixed Rate Mortgage Average in the United States (MORTGAGE30US)](https://fred.stlouisfed.org/series/MORTGAGE30US).
- [Mortgage-Risk — generate_data_set.R](https://github.com/IS403-NHOM8/Mortgage-Risk/blob/main/1_data_set/generate_data_set.R).
- [Mortgage-Risk — generator_snapshot_audit.csv](https://github.com/IS403-NHOM8/Mortgage-Risk/blob/main/1_data_set/data/processed/freddie_mac/generator_snapshot_audit.csv).
- `4_evaluation/results/eval_all_models.csv` — kết quả thực nghiệm của nhóm.

