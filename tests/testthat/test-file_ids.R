demo_lists <- function(to) {
  cfg <- yaml::read_yaml(file.path(to, "project.yml"))
  list(
    cfg = cfg,
    st = readxl::read_excel(cfg$`students-list`, col_types = the$col_types$admin_st),
    fc = readxl::read_excel(cfg$`faculty-list`, col_types = the$col_types$admin_fc)
  )
}

demo_utils <- function(d) {
  matching_utils(d$st, d$fc, d$cfg$`students-dir`, d$cfg$`faculty-dir`,
                 nc = d$cfg$digits, seed = 1)
}

test_that("a faculty file name in other letter case matches its seminar", {
  d <- demo_lists(demo_project())
  before <- demo_utils(d)

  f <- file.path(d$cfg$`faculty-dir`, "PROF01.xlsx")
  tmp <- file.path(d$cfg$`faculty-dir`, "tmp.xlsx")
  file.rename(f, tmp)
  file.rename(tmp, file.path(d$cfg$`faculty-dir`, "prof01.xlsx"))

  expect_null(file_ids_problem(d$fc, d$st, d$cfg$`faculty-dir`,
                               d$cfg$`students-dir`, d$cfg$digits))
  # ファイルの並び順が変わると jitter の乱数がずれるので、名前と、jitter の幅を超えない差を見る
  after <- demo_utils(d)
  for (k in c("Student", "Faculty")) {
    expect_identical(dimnames(after[[k]]), dimnames(before[[k]]))
    expect_lt(max(abs(after[[k]] - before[[k]])), 0.03)
  }
})

test_that("file_ids_problem passes the demo", {
  d <- demo_lists(demo_project())
  expect_null(file_ids_problem(d$fc, d$st, d$cfg$`faculty-dir`,
                               d$cfg$`students-dir`, d$cfg$digits))
})

test_that("file_ids_problem names seminars without a file and unknown students", {
  d <- demo_lists(demo_project())
  file.remove(file.path(d$cfg$`faculty-dir`, "PROF01.xlsx"))
  file.copy(xlsx_files(d$cfg$`students-dir`, full.names = TRUE)[1],
            file.path(d$cfg$`students-dir`, "99999999.xlsx"))

  msg <- file_ids_problem(d$fc, d$st, d$cfg$`faculty-dir`,
                          d$cfg$`students-dir`, d$cfg$digits)
  expect_match(msg, "教員ファイルが無いゼミ: PROF01")
  expect_match(msg, "学生一覧に無い学生ファイル: 99999999")
})
