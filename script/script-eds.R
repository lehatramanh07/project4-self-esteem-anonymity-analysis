# Trước khi thao tác với RStudio
## Tạo excel mới để : Gộp file (tạo cột identifie + anonyme => condition)
## xoá cột mail, cột giờ và cột đồng ý
## xoá các chữ "ans" trong cột "age"
## xoá câu hỏi có điểm 5

#Thư viện cần thiết
library(car)
library(psych)
library(effsize)

# Xem cấu trúc dữ liệu
## Mở file
data <- read.csv ("RESULTAT_COMBINATION.csv")
## chuyển tên cột từ câu hỏi sang Q1,2,3
noms_nets <- c(
  "condition",
  paste0("Q", 1:22), 
  "age", 
  "sexe")
names(data) <- noms_nets

# Mã hoá dữ liệu
## Mã hoá sexe 
data$sexe <- trimws(as.character(data$sexe)) # Xóa bỏ mọi khoảng trắng thừa ở hai đầu chữ (vì có 1 vài người type nhầm khoảng trắng ở cuối)
data$sexe <- car::recode(data$sexe, "'Masculin'='1'; 'Féminin'='2'; 'Je ne préfère pas répondre'='NA'") # Vì chỉ có 1 người tick vào Je ne préfère nên bỏ luôn cho dễ xử lý
table(data$sexe) # Kiểm tra lại kết quả
## Mã hoá thang đo 
  ### Mã hóa Thang đo Lòng tự trọng Rosenberg (9 cột đầu tiên sau Condition)
data$Q3 <- recode(data$Q3, "1=4; 2=3; 3=2; 4=1")
data$Q5 <- recode(data$Q5, "1=4; 2=3; 3=2; 4=1")
data$Q8 <- recode(data$Q8, "1=4; 2=3; 3=2; 4=1")
data$Q9 <- recode(data$Q9, "1=4; 2=3; 3=2; 4=1")
  ### Mã hóa Thang đo Mong muốn xã hội Marlowe-Crowne (13 cột tiếp theo)
    # Item où faux = 1
data$Q10 <- recode(data$Q10, "'FAUX'=1; 'VRAI'=0")
data$Q11 <- recode(data$Q11, "'FAUX'=1; 'VRAI'=0")
data$Q12 <- recode(data$Q12, "'FAUX'=1; 'VRAI'=0")
data$Q13 <- recode(data$Q13, "'FAUX'=1; 'VRAI'=0")
data$Q15 <- recode(data$Q15, "'FAUX'=1; 'VRAI'=0")
data$Q17 <- recode(data$Q17, "'FAUX'=1; 'VRAI'=0")
data$Q20 <- recode(data$Q20, "'FAUX'=1; 'VRAI'=0")
data$Q21 <- recode(data$Q21, "'FAUX'=1; 'VRAI'=0")
    # Item où vrai = 1
data$Q14 <- recode(data$Q14, "'VRAI'=1; 'FAUX'=0")
data$Q16 <- recode(data$Q16, "'VRAI'=1; 'FAUX'=0")
data$Q18 <- recode(data$Q18, "'VRAI'=1; 'FAUX'=0")
data$Q19 <- recode(data$Q19, "'VRAI'=1; 'FAUX'=0")
data$Q22 <- recode(data$Q22, "'VRAI'=1; 'FAUX'=0")

# Kiểm tra độ tin cậy nội bộ (Consistance interne) của các thang đo
  ## Thang đo Lòng tự trọng Rosenberg (9 items đã recode)
alpha(data[, c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9")])
  ## Thang đo Mong muốn xã hội Marlowe-Crowne (13 items đã recode)
alpha(data[, c("Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22")])


# Tạo VD
## Tính tổng điểm Marlowe-Crowne (từ Q10 đến Q22)
data$VD1_Marlowe <- rowSums(data[, c("Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22")], na.rm = TRUE)
## Tính tổng điểm Rosenberg (từ Q1 đến Q9)
data$VD2_Rosenberg <- rowSums(data[, c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9")], na.rm = TRUE)

# Tạo VI : Tạo biến VI2 (Chia nhóm Lòng tự trọng) 
  ## Lúc làm khảo sát, không ai tự khai họ là "Tự trọng cao" hay "Thấp" -> dùng lệnh ifelse để tự phân loại họ thành 2 nhóm "Haute" và "Faible
  ## Không tạo biến cho VI1 (tính ẩn danh) vì nó đã được khi chúng ta tạo forme, và đã được tạo ra cột condition khi gộp dữ liệu
mediane_rosenberg <- median(data$VD2_Rosenberg, na.rm = TRUE) # Tìm điểm trung vị của cột Rosenberg
data$VI2_Estime <- ifelse(data$VD2_Rosenberg > mediane_rosenberg, "Haute", "Faible") # Tạo cột VI2_Estime mới (Nếu điểm > trung vị thì gán là Haute, ngược lại là Faible)
  ## Bắt buộc: Ép kiểu dữ liệu thành dạng phân loại (Factor) để chuẩn bị vẽ biểu đồ
data$VI2_Estime <- as.factor(data$VI2_Estime)
data$Condition <- as.factor(data$condition) 

# Statistiques descriptives
# Khám phá các biến sociodémographiques
  ## Kiểm tra phân bổ ban đầu của 2 biên sexe và âge 
# Kiểm tra Giới tính (Biến định danh/Qualitative)
table(data$sexe)
prop.table(table(data$sexe)) * 100 # Để xem tỷ lệ %
# Kiểm tra Độ tuổi (Biến định lượng/Quantitative)
library(psych)
describe(data$age) # Lấy trung bình (mean), độ lệch chuẩn (sd), min, max của tuổi

# So sánh Lòng tự trọng giữa Nam và Nữ => Giới tính có phải biến nhiễu không ? 
  ## Bước này để xem tuổi có phải là một biến nhiễu không
data_clean <- subset(data, sexe == 1 | sexe == 2) ## vì có người chọn autre nên phải clean trước
data_clean$sexe <- as.factor(data_clean$sexe)
  ##Chạy Test T 2 VD
t.test(VD2_Rosenberg ~ sexe, data = data_clean, var.equal = TRUE)
  ## p-value của Nhóm 1 có điểm trung bình là 27.35, cao hơn một chút so với Nhóm 2 (25.13) 
  ## Kết luận: Tuy nhiên, với p=0.07>0.05, sự chênh lệch này không có ý nghĩa thống kê => Giới tính không ảnh hưởng đến mức độ lòng tự trọng của người tham gia
t.test(VD1_Marlowe ~ sexe, data = data_clean, var.equal = TRUE)
  ## Nhóm 1 (m=5.15) và Nhóm 2 (m=5.41) có điểm trung bình gần như tương đương nhau.
  ## Với p=0.74, lớn hơn rất nhiều so với 0.05, hoàn toàn không có sự khác biệt mang ý nghĩa thống kê giữa hai giới tính về mức độ mong muốn xã hội

# Tuổi có là vấn đề dẫn đến nhiễu không ? 
  ## Âge et l'estime de soi 
    ## Vẽ biểu đồ phân tán (Scatterplot)
plot(data$age, data$VD2_Rosenberg, 
     main = "Relation entre l'âge et l'estime de soi", 
     xlab = "Âge", ylab = "Score de l'estime de soi")
    ## Chạy Test Tương quan Pearson -> Tuổi là một biến quantitative, và VD2_Rosenberg cũng là biến liên tục => không dùng Test T, mà phải dùng Hệ số tương quan (Coefficient de corrélation de Bravais-Pearson)
cor.test(data$age, data$VD2_Rosenberg)
  ## Âge et l'anonymat
plot(data$age, data$VD1_Marlowe, 
     main = "Relation entre l'âge et l'anonymat", 
     xlab = "Âge", ylab = "Score de désirabilité sociale")
cor.test(data$age, data$VD1_Marlowe)
  ## Với l'estime de soi : Giá trị p−value=0.3218. Vì p>0.05 và Hệ số tương quan r=0.13 (rất nhỏ) => Không có mối liên hệ mang ý nghĩa thống kê giữa tuổi tác và lòng tự trọng.
  ## Với l'anonymat : p−value=0.1018. Tương tự, p>0.05 và Hệ số tương quan r=0.21. Dù có một xu hướng dương rất nhẹ, nhưng vì p>0.05, xu hướng này chỉ là do ngẫu nhiên chứ không có ý nghĩa trong tổng thể.


# Vẽ biểu đồ cho 2 biến độc lâp 
  ## Vẽ Boxplot để tìm giá trị ngoại lai (outliers)
boxplot(VD1_Marlowe ~ condition * VI2_Estime, data = data,
        main = "Désirabilité sociale selon l'anonymat et l'estime de soi")
    ## Hai vòng tròn nhỏ nằm tách biệt ở mốc điểm 12 trên biểu đồ Boxplot chính là các giá trị ngoại lai (outliers / données aberrantes)
    ## rong số 60 người tham gia của bạn, có 2 người đã đạt điểm số 12 trên thang đo Marlowe-Crowne. Đối với nhóm mà họ thuộc về (có thể là nhóm Ẩn danh hoặc Định danh)
  ## Bảng thống kê mô tả (Để lấy Trung bình và Độ lệch chuẩn cho báo cáo)
describeBy(data$VD1_Marlowe, group = list(data$condition, data$VI2_Estime))
    ## tính toán các chỉ số thống kê cơ bản cho từng nhóm nhỏ trong dữ liệu :  để xuất ra một bảng tóm tắt các giá trị thống kê quan trọng như: Điểm trung bình (mean), độ lệch chuẩn (sd), trung vị (median), giá trị nhỏ nhất (min), giá trị lớn nhất (max), v.v. 
    ## data$VD1_Marlowe : Lệnh này báo cho RStudio biết rằng bạn muốn tính toán các con số trên dựa trên tổng điểm Marlowe-Crowne (mức độ mong muốn xã hội).
    ## group = list(data$condition, data$VI2_Estime): Thay vì tính điểm trung bình cho toàn bộ 60 người gom chung lại, lệnh này yêu cầu RStudio cắt nhỏ dữ liệu ra theo sự kết hợp của 2 Biến độc lập (VI1 và VI2) 
      ## Nhóm Ẩn danh (Anonyme) + Lòng tự trọng Cao (Haute)
      ## Nhóm Ẩn danh (Anonyme) + Lòng tự trọng Thấp (Faible)
      ## Nhóm Định danh (Identifié) + Lòng tự trọng Cao (Haute)
      ## Nhóm Định danh (Identifié) + Lòng tự trọng Thấp (Faible)


# Conditions d'application
## Trước khi chạy Test T cho 2 mẫu độc lập, bắt buộc bạn phải kiểm tra 2 điều kiện
## Tính phân phối chuẩn (Normalité): Kiểm tra bằng test Shapiro-Wilk. 
  ## Nếu phân phối dữ liệu của một nhóm không chuẩn (ví dụ: điểm số bị lệch hẳn về một bên, hoặc biểu đồ có 2 đỉnh/bimodale), thì điểm trung bình không còn là con số đại diện tốt cho xu hướng tập trung của nhóm đó nữa (trong trường hợp này dùng trung vị - médiane sẽ chính xác hơn).
  ## Sự vi phạm phân phối chuẩn không ảnh hưởng quá nghiêm trọng đến kết quả trừ khi mẫu của bạn quá nhỏ (dưới 10 người), tuy nhiên theo quy chuẩn khoa học, bạn vẫn bắt buộc phải kiểm tra và báo cáo minh bạch quyết định của mình.
## Đồng nhất phương sai (Homogénéité des variances): Kiểm tra bằng test Levene.
  ## Phương sai (variance) thể hiện mức độ phân tán của các điểm số xung quanh mức trung bình. Để so sánh 2 nhóm công bằng, độ phân tán của 2 nhóm phải tương đương nhau.
  ## Nếu phương sai đồng nhất (p > 0.05): Bạn dùng Test T chuẩn.
  ## Nếu phương sai KHÔNG đồng nhất (p < 0.05): Bạn bắt buộc phải chuyển sang dùng Test T với hiệu chỉnh Welch (Correction de Welch).
## KIỂM TRA ĐIỀU KIỆN CHO H1 (Biến VI1: Tính ẩn danh)
by(data$VD1_Marlowe, data$condition, shapiro.test) # Phân phối chuẩn
leveneTest(data$VD1_Marlowe ~ data$condition) # Đồng nhất phương sai
## KIỂM TRA ĐIỀU KIỆN CHO H2 (Biến VI2: Lòng tự trọng)
by(data$VD1_Marlowe, data$VI2_Estime, shapiro.test)
leveneTest(data$VD1_Marlowe ~ data$VI2_Estime)
## Conclusion : Cách đọc kết quả 
  ## Test Shapiro-Wilk : H0 : 
    ## VI1 (tính ẩn danh) : data$condition: Anonyme (p-value = 0.4123); data$condition: Identifie (p-value = 0.7833) 
    ## VI2 (lòng tự trọng) : data$VI2_Estime: Faible (p-value = 0.8133); ata$VI2_Estime: Haute (p-value = 0.8098)
    ## H0 (của p-value) : Phân phối của dữ liệu trong nhóm không có sự khác biệt so với phân phối chuẩn lý thuyết 
  ## Test Levene : Test Levene không nhìn vào từng nhóm riêng lẻ, mà nó so sánh các nhóm với nhau 
  ## Nhiệm vụ của Levene là trả lời câu hỏi: "Mức độ phân tán dữ liệu của nhóm Anonyme có bằng với nhóm Identifie hay không?" (Variance 1 = Variance 2). 
  ## Vì đây là một phép so sánh trực tiếp giữa 2 nhóm, nên phần mềm gộp chung lại và chỉ xuất ra 1 giá trị p-value duy nhất cho toàn bộ phép thử
    ## VI1 (tính ẩn danh) : p-value = 0.4632. Vì p>0.05, bạn kết luận là phương sai giữa 2 nhóm Ẩn danh và Định danh là đồng nhất (bằng nhau)
    ## VI2 (lòng tự trọng) : p-value = 0.6599. Vì p>0.05, bạn kết luận là phương sai giữa 2 nhóm tự trọng thấp và tự trọng cao là đồng nhất (bằng nhau)
    ## H0 (của p-value) : Phương sai giữa các nhóm là đồng nhất (tương đương nhau). Vì p-value > 0.05, chúng ta không thể bác bỏ H0, do đó kết luận phương sai giữa các nhóm là đồng nhất.

# Chạy Kiểm định giả thuyết (Test d'hypothèse)
## TEST D'HYPOTHÈSE CHO H1 (V1 - Tính ẩn danh)
t.test(data$VD1_Marlowe ~ data$condition, var.equal = TRUE)
## TEST D'HYPOTHÈSE CHO H2 (VI2 - Lòng tự trọng)
t.test(data$VD1_Marlowe ~ data$VI2_Estime, var.equal = TRUE)
## Cách đọc kết quả 
  ## VI1 (tính ẩn danh) 
    ## H0: Không có sự khác biệt về điểm mong muốn xã hội giữa nhóm Ẩn danh và Định danh.
    ## H1: Có sự khác biệt về điểm mong muốn xã hội giữa nhóm Ẩn danh và Định danh.
    ## Kết qủa : t = -1.7774, df = 58, p-value = 0.08075. Giá trị p−value thu được là 0.08>0.05, do đó chúng ta không thể bác bỏ giả thuyết H0 (On ne peut pas rejeter H0)
    ## Conclusion : Không có sự khác biệt về điểm mong muốn xã hội giữa nhóm Ẩn danh và Định danh.
  ## VI2 (lòng tự trọng)
    ## H0: Không có sự khác biệt về điểm mong muốn xã hội giữa nhóm có lòng tự trọng thấp và cao.
    ## H1: Có sự khác biệt về điểm mong muốn xã hội giữa nhóm có lòng tự trọng thấp và cao.
    ## Kết quả : t = 0.1078, df = 58, p-value = 0.9145 
    ## Conclusion : Giá trị p−value thu được là 0.91>0.05, do đó chúng ta không thể bác bỏ giả thuyết H0

# Kích thước hiệu ứng (Taille d'effet - Cohen's d)
## Kích thước hiệu ứng cho H1
cohen.d(data$VD1_Marlowe ~ data$condition)
## Kích thước hiệu ứng cho H2
cohen.d(data$VD1_Marlowe ~ data$VI2_Estime)
## Cách đọc kết quả 
  ## H1 : d estimate: -0.4589134 (small) -> ý nghĩa : Giá trị tuyệt đối là 0.46. Con số này nằm giữa mức Nhỏ (0.20) và Trung bình (0.50) theo thang của Cohen, ngấp nghé mức trung bình
    ## p−value của H1 lúc nãy là 0.08>0.05 (không có ý nghĩa thống kê). Tuy nhiên, một d=0.46 cho thấy thực sự có một sự khác biệt đáng chú ý trong thực tế giữa nhóm Ẩn danh và Định danh. Giáo viên từng lưu ý: việc p>0.05 đôi khi chỉ là do mẫu của bạn hơi nhỏ (60 người) nên test thống kê chưa đủ "sức mạnh", chứ kích thước hiệu ứng 0.46 chứng tỏ tính ẩn danh có tác động nhất định đến việc nói dối.
  ## H2 : d estimate: 0.02822836 (negligible) -> ý nghĩa : Giá trị 0.03 là cực kỳ nhỏ (nhỏ hơn rất nhiều so với mốc 0.20). RStudio gọi nó là negligible (không đáng kể)
    ## Điều này hoàn toàn khớp với p−value=0.91 ban nãy => biến Lòng tự trọng thực sự không tạo ra bất kỳ khác biệt nào lên điểm mong muốn xã hội.