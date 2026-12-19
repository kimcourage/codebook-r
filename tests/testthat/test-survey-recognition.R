survey_book <- function(v, code, meaning, label = "", type = "") {
  list(records = normalize_codebook_records(data.frame(variable = v, label = label,
    value_code = code, value_label = meaning, note = "", storage_type = type,
    source_file = "survey.xlsx", source_loc = paste0("row ", seq_along(code)))))
}

test_that("merged survey definitions retain their exact row, meaning and text codes", {
  table <- rbind(c("변수명", "변수 설명", "값코드", "변수값 설명"),
    c("q", "소득 여부", "", ""), c("", "", "1", "예"), c("", "", "5", "아니오"),
    c("amount", "저축액", "", ""))
  r <- parse_tabular_codebook(table, "survey.xlsx", "소득")$records
  expect_equal(r$variable, c("q", "q", "q", "amount"))
  expect_equal(r$value_label[3], "아니오")
  expect_equal(r$source_loc[3], "소득!row 4")
  table <- rbind(c("항목번호", "항목명", "코드", "코드의미 및 단위", "타입"),
    c("1", "지역", "01", "첫째", "Y"), c("", "", "02", "둘째", ""))
  r <- parse_tabular_codebook(table, "survey.xlsx")$records
  expect_equal(r$value_code, c("01", "02"))
  expect_equal(r$item_position[1], "1")
  expect_identical(r$storage_type[1], "Y")
})

test_that("each survey field uses its own response definitions and raw missing evidence", {
  d <- data.frame(a = haven::labelled(c(0, 1, -9), c(아니오=0, 예=1, 모르겠음=-9)),
    b = c(1,5,5), amount = haven::labelled(c(0,10,-8), c(응답거부=-8)))
  b <- survey_book(c("a","a","b","b","amount"), c("0","1","1","5",""),
    c("아니오","예","예","아니오",""), label=c("참여","참여","소득 여부","소득 여부","저축액"))
  r <- codebook_candidates(d,b,initial_mapping(d,b$records))
  expect_setequal(r$variable[r$operation=="factor"],c("a","b"))
  expect_setequal(r$variable[r$operation=="set_na"],c("a","amount"))
  expect_true(all(grepl("Source value labels",r$evidence[r$operation=="set_na"])))
  y <- apply_approved_rules(d,r)$data
  expect_identical(as.character(y$a),c("아니오","예",NA_character_))
  expect_identical(as.character(y$b),c("예","아니오","아니오"))
  expect_equal(as.numeric(y$amount),c(0,10,NA))
})

test_that("conflicting source labels, all-missing fields and noncategorical types prevent inference", {
  b <- survey_book("q",c("1","5"),c("예","아니오"),"설문")
  d <- data.frame(q = haven::labelled(c(1,5),c(아니오=1,예=5)))
  m <- initial_mapping(d,b$records)
  expect_equal(nrow(codebook_candidates(d,b,m)),0L)
  expect_match(codebook_comparison(d,b,m)$findings,"conflict")
  d$q <- haven::labelled(c(10,20),c(거절=-8))
  r <- codebook_candidates(d,b,m)
  expect_identical(r$operation,"labels")
  y <- apply_approved_rules(d,r)$data$q
  expect_identical(attr(y,"labels"),attr(d$q,"labels"))
  for(x in list(c(NA_real_,NA_real_),c(1,25))) {
    d$q <- x
    expect_false("factor" %in% codebook_candidates(d,b,m)$operation)
  }
  d$q <- c(1,5); b$records$storage_type <- "N"
  expect_false("factor" %in% codebook_candidates(d,b,m)$operation)
})

test_that("layout, source labels and exclusions control alternate-name matches", {
  d <- data.frame(a=1,b=1,c=1,d=1,구입_여부=1)
  b <- survey_book(c("a","b","c","d","구입여부"),rep("1",5),rep("있음",5))
  b$records$item_position <- as.character(seq_len(5))
  m <- initial_mapping(d,b$records)
  expect_identical(m$data_variable[5],"구입_여부")
  m$data_variable[5] <- ""
  expect_identical(initial_mapping(d,b$records,m)$data_variable[5],"")
  expect_identical(initial_mapping(d[c(2,1,3,4,5)],b$records)$data_variable[5],"")
  d[[5]] <- 9
  expect_identical(initial_mapping(d,b$records)$data_variable[5],"")
  d <- data.frame(hhid=1)
  b <- survey_book("HHID","","","가구아이디")
  expect_identical(initial_mapping(d,b$records)$data_variable,"")
  attr(d$hhid,"label") <- "가구아이디"
  expect_identical(initial_mapping(d,b$records)$data_variable,"hhid")
})

test_that("district names refer to a province-district pair", {
  t <- rbind(c("시도코드","시도명","시군구코드","시군구명"),
             c("11","서울","010","종로"),c("21","부산","010","중구"))
  ref <- normalize_codebook_records(parse_tabular_codebook(t,"survey.xlsx")$records)
  b <- survey_book("행정구역시도코드", c("11","21"), c("서울","부산"))
  b$records <- rbind(b$records,ref)
  d <- data.frame(행정구역시도코드=c(11,21,11),행정구역시군구코드=c("010","010","050"))
  m <- initial_mapping(d,b$records)
  report <- codebook_comparison(d,b,m)
  expect_match(report$findings[2],"Unlisted province and district combinations \\(1\\)")
  r <- codebook_candidates(d,b,m)
  expect_false("행정구역시군구코드" %in% r$variable)
})

test_that("default CSV import detects Korean text after an ASCII prefix and protects leading zeroes", {
  file <- tempfile(fileext=".csv")
  rows <- c("id,text",rep("001,A",2050),"002,한글")
  writeBin(charToRaw(iconv(paste(rows,collapse="\n"),"UTF-8","CP949")),file)
  d <- read_dataset(file)
  expect_identical(tail(d$id,1),"002")
  expect_identical(tail(d$text,1),"한글")
  code <- tempfile(fileext=".csv")
  writeBin(charToRaw(iconv("항목명,코드,코드의미 및 단위\n상태,01,기혼","UTF-8","CP949")),code)
  b <- read_codebooks(data.frame(name="book.csv",datapath=code))
  expect_identical(b$records$value_code,"01")
  expect_identical(b$records$value_label,"기혼")
})

test_that("a substantive no with an applicability note stays a valid response", {
  b <- survey_book("q", c("1","5"), c("예","아니오(해당없음)"))
  d <- data.frame(q=c(1,5))
  r <- codebook_candidates(d,b,initial_mapping(d,b$records))
  expect_identical(r$operation,"factor")
  expect_identical(as.character(apply_approved_rules(d,r)$data$q),c("예","아니오(해당없음)"))
})
