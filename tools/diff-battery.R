args <- commandArgs(TRUE)
lib <- args[1]; out <- args[2]
.libPaths(c("/tmp/hmsdev", .libPaths()))
suppressMessages({
  if (lib == "hms") library(hms) else library(hmslite)
  library(vctrs); library(tibble)
})
options(cli.num_colors = 1L, crayon.enabled = FALSE, width = 80L, pillar.width = 80L)

vals <- c(0, 1, 0.5, 59.999999, 59.9999999, 60, 3599.999999, 3600, 3661.5,
          86399, 86400, 90000, 360000, 3600000, -1, -0.25, -3661.5, -86400,
          1e-6, 1e-7, 5e-7, 123456789.123456, 1/3, 2/3, 100.1, NA)
E <- list()
add <- function(name, code) E[[name]] <<- code

for (i in seq_along(vals)) {
  v <- deparse(vals[i])
  add(paste0("chr_", i), sprintf("as.character(hms(%s))", v))
  add(paste0("fmt_", i), sprintf("format(hms(%s))", v))
  add(paste0("print_", i), sprintf("hms(%s)", v))
  add(paste0("tib_", i), sprintf("tibble(x = hms(%s))", v))
}
add("chr_all", "as.character(hms(vals))")
add("fmt_all", "format(hms(vals))")
add("print_all", "hms(vals)")
add("tib_all", "tibble(x = hms(vals))")
add("tib_pos", "tibble(x = hms(vals[vals >= 0 & !is.na(vals)]))")
add("tib_small", "tibble(x = hms(c(0, 5, 65, NA, 0.5)))")
add("tib_hours", "tibble(x = hms(c(5, 3605, NA, 7200.25)))")
add("tib_na_first", "tibble(x = hms(c(NA, 3605, 5)))")
add("tib_na_first2", "tibble(x = hms(c(NA, 65, 5)))")
add("tib_neg", "tibble(x = hms(c(-5, 3605, 65)))")
add("tib_allna", "tibble(x = hms(c(NA, NA)))")
add("tib_empty", "tibble(x = hms())")
add("tib_multi", "tibble(a = 1:3, b = hms(hours = 1:3), c = hms(seconds = c(1.5, 2, 3)))")
add("glimpse_like", "format(tibble(x = hms(c(1, 3601))))")
add("ptype_abbr", "vec_ptype_abbr(hms(1))")
add("ptype_full", "vec_ptype_full(hms(1))")
add("pillar_type", "pillar::type_sum(hms(1))")
add("tib_header", "capture.output(print(tibble(x = hms(1)), n = 1))")

strs <- c("01:02:03", "1:2:3", "01:02", "1:02:03.5", " 01:02:03", "01:02:03 ", "24:00:00",
          "23:59:60", "-01:00:00", "", "abc", NA, "01:02:03.123456789", "00:00:00.000001",
          "12:34:56.789", "25:00:00", "1", "12:60:00", "99:99:99", "00:00", "0:0:0",
          "01:02:03abc", "T01:02:03", "01-02-03", "12:34:56,5")
for (i in seq_along(strs)) {
  s <- deparse(strs[i])
  add(paste0("phms_", i), sprintf("parse_hms(%s)", s))
  add(paste0("phm_", i), sprintf("parse_hm(%s)", s))
  add(paste0("ashms_chr_", i), sprintf("as_hms(%s)", s))
}
add("phms_vec", "parse_hms(strs)")
add("phm_vec", "parse_hm(strs)")
add("parse_factor", "parse_hms(factor('01:02:03'))")

for (i in seq_along(vals)) {
  v <- deparse(vals[i])
  for (d in -6:7) {
    add(sprintf("round_%d_%d", i, d), sprintf("round_hms(hms(%s), digits = %d)", v, d))
    add(sprintf("trunc_%d_%d", i, d), sprintf("trunc_hms(hms(%s), digits = %d)", v, d))
  }
  for (s in c(1, 7, 60, 90, 3600)) {
    add(sprintf("round_s_%d_%s", i, s), sprintf("round_hms(hms(%s), secs = %s)", v, s))
  }
}
add("ceil", "ceiling_hms(hms(c(1.2, 59.5, 61)), secs = 60)")
add("floor", "floor_hms(hms(c(1.2, 59.5, 61, -1)), secs = 60)")
add("round_both", "round_hms(hms(1), secs = 1, digits = 1)")
add("round_none", "round_hms(hms(1))")

add("hms1", "hms(1)"); add("hms2", "hms(1, 2)"); add("hms3", "hms(1, 2, 3)")
add("hms4", "hms(1, 2, 3, 4)"); add("hms_min", "hms(minutes = 90)")
add("hms_hrs", "hms(hours = 1.5)"); add("hms_days", "hms(days = 1)")
add("hms_nonconsec", "hms(seconds = 1, hours = 1)")
add("hms_nonconsec2", "hms(minutes = 1, days = 1)")
add("hms_len", "hms(1:3, 1:2)"); add("hms_len2", "hms(1:3, 1)")
add("hms_chr", "hms('a')"); add("hms_na", "hms(NA)"); add("hms_nal", "hms(NA_character_)")
add("hms_int", "hms(1L, 2L, 3L)"); add("hms_empty", "hms()"); add("hms_zero", "hms(numeric())")
add("hms_zero1", "hms(numeric(), 1)"); add("hms_inf", "hms(Inf)"); add("hms_nan", "hms(NaN)")
add("hms_neg", "hms(-1, -2)"); add("hms_names", "hms(c(a = 1, b = 2))")
add("hms_lgl", "hms(TRUE)")
add("hms_null", "hms(NULL)")
add("new_hms", "new_hms(1)"); add("new_hms_int", "new_hms(1L)"); add("new_hms_chr", "new_hms('a')")
add("is_hms", "c(is_hms(hms(1)), is_hms(1), is_hms(as.difftime(1, units='secs')))")
add("attr_units", "attributes(hms(1))"); add("typeof", "typeof(hms(1L))")

tz <- c("UTC", "Europe/Berlin", "America/New_York")
for (z in tz) {
  ct <- sprintf("as.POSIXct('2026-12-14 13:26:05.5', tz = '%s')", z)
  add(paste0("ct_", z), sprintf("as_hms(%s)", ct))
  add(paste0("lt_", z), sprintf("as_hms(as.POSIXlt(%s))", ct))
  add(paste0("ct_tz_", z), sprintf("as_hms(%s, tz = 'Asia/Tokyo')", ct))
}
add("ct_dst", "as_hms(as.POSIXct('2026-03-29 02:30:00', tz = 'Europe/Berlin'))")
add("ct_dst2", "as_hms(as.POSIXct('2026-10-25 02:30:00', tz = 'Europe/Berlin'))")
add("ct_na", "as_hms(as.POSIXct(NA))")
add("ct_vec", "as_hms(as.POSIXct(c('2026-12-14 00:00:00', '2026-12-14 23:59:59.999'), tz = 'UTC'))")
add("ct_notz", "as_hms(as.POSIXct('2026-12-14 13:26:05'))")
add("as_num", "as_hms(c(1, NA, 3661))"); add("as_int", "as_hms(1:3)"); add("as_lgl_na", "as_hms(NA)")
add("as_lgl", "as_hms(TRUE)"); add("as_date", "as_hms(Sys.Date())"); add("as_null", "as_hms(NULL)")
add("as_list", "as_hms(list(1))"); add("as_fac", "as_hms(factor('01:02:03'))")
add("as_chr_bad", "as_hms(c('01:02:03', 'foo', 'bar'))")
add("as_chr_ok", "as_hms(c('01:02:03', NA))")
add("as_chr_many", "as_hms(rep('x', 8))")
add("as_chr_empty", "as_hms(character())")
add("as_hms_hms", "as_hms(hms(1))")
for (u in c("secs", "mins", "hours", "days", "weeks")) {
  add(paste0("as_dt_", u), sprintf("as_hms(as.difftime(c(1.5, NA, -2), units = '%s'))", u))
}
add("as_dt_empty", "as_hms(as.difftime(numeric(), units = 'mins'))")
add("as_dt_sub", "as_hms(as.difftime(1, units='secs') / 3)")
add("as_hms_dots", "as_hms(1, foo = 2)")
add("as_hms_bad", "as_hms(1i)")
add("as_posixct", "as.POSIXct(hms(3661.5))"); add("as_posixct_vec", "as.POSIXct(hms(c(0, 86400, NA)))")
add("as_posixct_tz", "as.POSIXct(hms(3661), tz = 'Europe/Berlin')")
add("as_posixlt", "as.POSIXlt(hms(3661.5))")
add("as_posixlt_tz", "as.POSIXlt(hms(3661.5), tz = 'Europe/Berlin')")
add("as_posixct_fmt", "format(as.POSIXct(hms(3661.5)), '%H:%M:%OS3')")
add("as_posixct_class", "class(as.POSIXct(hms(1)))"); add("as_posixct_tzone", "attr(as.POSIXct(hms(1)), 'tzone')")
add("as_posixlt_tzone", "attr(as.POSIXlt(hms(1)), 'tzone')")
add("as_numeric", "as.numeric(hms(3661))"); add("as_numeric_u", "as.numeric(hms(3661), units = 'mins')")
add("as_double", "as.double(hms(3661))"); add("as_int2", "as.integer(hms(3661))")
add("as_df", "as.data.frame(hms(1:2))"); add("df_col", "data.frame(a = hms(1:2))$a")
add("df_print", "data.frame(a = 1:2, b = hms(c(1, 3601)))")
add("df_rbind", "rbind(data.frame(a = hms(1)), data.frame(a = hms(2)))$a")
add("df_merge", "merge(data.frame(k = 1:2, a = hms(1:2)), data.frame(k = 1:2, b = 3:4))")
add("df_order", "data.frame(a = hms(c(3, 1, 2)))[order(hms(c(3, 1, 2))), , drop = FALSE]")
add("df_str", "capture.output(str(data.frame(a = hms(1:2))))")
add("str_hms", "capture.output(str(hms(1:2)))")
add("summary_hms", "capture.output(print(summary(hms(1:4))))")
add("df_summary", "capture.output(print(summary(data.frame(a = hms(1:4)))))")

x <- "hms(c(1, 2, 3))"; y <- "hms(c(10, 20, 30))"; d <- "as.difftime(c(1, 2, 3), units = 'mins')"
ops <- c("+", "-", "*", "/", "<", "==", ">=", "%/%", "%%")
for (op in ops) {
  add(paste0("hh", op), sprintf("%s %s %s", x, op, y))
  add(paste0("hd", op), sprintf("%s %s %s", x, op, d))
  add(paste0("dh", op), sprintf("%s %s %s", d, op, x))
  add(paste0("hn", op), sprintf("%s %s 2", x, op))
  add(paste0("nh", op), sprintf("2 %s %s", op, x))
  add(paste0("hnv", op), sprintf("%s %s c(10, 20, 30)", x, op))
}
add("hh_len", "hms(1:2) + hms(1:3)")
add("neg", "-hms(1:2)"); add("plus", "+hms(1:2)")
add("date_plus", "as.Date('2016-03-31') + hms(days = 1)")
add("hms_date", "hms(days = 1) + as.Date('2016-03-31')")
add("ct_plus", "as.POSIXct('2026-01-01', tz='UTC') + hms(3600)")
add("hms_ct", "hms(3600) + as.POSIXct('2026-01-01', tz='UTC')")
add("ct_minus", "as.POSIXct('2026-01-01', tz='UTC') - hms(3600)")
add("lt_plus", "as.POSIXlt('2026-01-01', tz='UTC') + hms(3600)")
add("date_minus", "as.Date('2016-03-31') - hms(days = 1)")
add("ct_ct", "as.POSIXct('2026-01-02', tz='UTC') - as.POSIXct('2026-01-01', tz='UTC')")
add("mean", "mean(hms(1:3))"); add("sum", "sum(hms(1:3))"); add("min", "min(hms(1:3))")
add("max", "max(hms(c(3, 1, NA)), na.rm = TRUE)"); add("range", "range(hms(c(3, 1)))")
add("diff", "diff(hms(c(1, 5, 20)))"); add("cumsum", "cumsum(hms(1:3))")
add("median", "median(hms(1:4))"); add("quantile", "quantile(hms(1:5), .5)")
add("abs", "abs(hms(-1))"); add("round_base", "round(hms(1.55), 1)"); add("floor_base", "floor(hms(1.55))")
add("trunc_base", "trunc(hms(1.55))"); add("ceiling_base", "ceiling(hms(1.55))")
add("sqrt", "sqrt(hms(4))"); add("exp", "exp(hms(1))"); add("signif", "signif(hms(123.456), 2)")
add("prod", "prod(hms(1:3))"); add("var", "var(hms(1:3))")
add("sort", "sort(hms(c(3, 1, 2)))"); add("rev", "rev(hms(1:3))"); add("order", "order(hms(c(3, 1, 2)))")
add("rank", "rank(hms(c(3, 1, 2)))"); add("which_max", "which.max(hms(c(3, 1, 2)))")
add("unique", "unique(hms(c(1, 2, 1, NA, NA)))"); add("dup", "duplicated(hms(c(1, 2, 1)))")
add("rep", "rep(hms(1:2), 2)"); add("rep_each", "rep(hms(1:2), each = 2)"); add("rep_len", "rep_len(hms(1:2), 5)")
add("c1", "c(hms(1), hms(2))"); add("c2", "c(hms(1), 2)"); add("c3", "c(2, hms(1))")
add("c4", "c(hms(1), as.difftime(1, units = 'mins'))"); add("c5", "c(as.difftime(1, units = 'mins'), hms(1))")
add("c6", "c(hms(1), NA)"); add("c7", "c(hms(1), 'a')"); add("c8", "c(hms(1), '00:00:02')")
add("c9", "c(hms(), hms())"); add("c10", "c(hms(1), NULL)"); add("c11", "c(hms(1), as.POSIXct('2026-01-01', tz = 'UTC'))")
add("c12", "c(hms(1), Sys.Date())"); add("c13", "c(hms(a = 1), hms(b = 2))"); add("c14", "c(hms(1), TRUE)")
add("vec_c1", "vec_c(hms(1), hms(2))"); add("vec_c2", "vec_c(hms(1), 2)"); add("vec_c3", "vec_c(hms(1), as.difftime(1, units = 'mins'))")
add("vec_c4", "vec_c(as.difftime(1, units = 'mins'), hms(1))"); add("vec_c5", "vec_c(hms(1), NA)")
add("vec_c6", "vec_c(hms(1), 'a')"); add("vec_c7", "vec_c(hms(1), 1L)"); add("vec_c8", "vec_c(hms(1), '00:00:02')")
add("vec_c9", "vec_c(hms(1), as.POSIXct('2026-01-01', tz='UTC'))")
add("vec_cast1", "vec_cast(1, hms())"); add("vec_cast2", "vec_cast(hms(1), double())")
add("vec_cast3", "vec_cast(hms(1), character())"); add("vec_cast4", "vec_cast(hms(3661), as.POSIXct(0, tz = 'UTC'))")
add("vec_cast5", "vec_cast(as.POSIXct('2026-12-14 13:26:05', tz = 'UTC'), hms())")
add("vec_cast6", "vec_cast(hms(1), as.difftime(1, units = 'mins'))"); add("vec_cast7", "vec_cast(as.difftime(1, units='mins'), hms())")
add("vec_cast8", "vec_cast('01:02:03', hms())"); add("vec_cast9", "vec_cast('foo', hms())"); add("vec_cast10", "vec_cast(1L, hms())")
add("vec_cast11", "vec_cast(NA, hms())"); add("vec_cast12", "vec_cast(hms(1.5), integer())"); add("vec_cast13", "vec_cast(TRUE, hms())")
add("vec_cast14", "vec_cast(hms(1), as.POSIXlt(0, tz = 'UTC'))"); add("vec_cast15", "vec_cast(Sys.Date(), hms())")
add("vec_ptype2a", "vec_ptype2(hms(1), hms(2))"); add("vec_ptype2b", "vec_ptype2(hms(1), as.difftime(1, units='mins'))")
add("vec_ptype2c", "vec_ptype2(as.difftime(1, units='mins'), hms(1))"); add("vec_ptype2d", "vec_ptype2(hms(1), 1)")
add("vec_ptype2e", "vec_ptype2(hms(1), NA)"); add("vec_ptype2f", "vec_ptype2(hms(1), 'a')")
add("vec_ptype2g", "vec_ptype2(1, hms(1))"); add("vec_ptype2h", "vec_ptype2(hms(1), 1L)")
add("vec_slice", "vec_slice(hms(1:3), 2)"); add("vec_rep", "vec_rep(hms(1:2), 2)"); add("vec_unique", "vec_unique(hms(c(1, 1, 2)))")
add("vec_assign", "vec_assign(hms(1:3), 2, hms(10))"); add("vec_init", "vec_init(hms(1), 2)"); add("vec_sort", "vec_sort(hms(c(3, 1)))")
add("vec_equal", "vec_equal(hms(1:2), hms(c(1, 3)))"); add("vec_compare", "vec_compare(hms(1:2), hms(c(2, 1)))")
add("vec_proxy", "vec_proxy(hms(1:2))"); add("vec_data", "vec_data(hms(1:2))"); add("vec_is", "vec_is(hms(1), hms())")
add("vec_size", "vec_size(hms(1:3))"); add("vec_ptype", "vec_ptype(hms(1:3))"); add("vec_c_empty", "vec_c(hms(), hms(1))")
add("vec_split", "vec_split(hms(1:3), c(1, 1, 2))")
add("vec_cbind", "vec_rbind(data.frame(a = hms(1)), data.frame(a = hms(2)))$a")
add("vec_rbind_mixed", "vec_rbind(data.frame(a = hms(1)), data.frame(a = as.difftime(1, units='mins')))$a")
add("vec_rbind_num", "vec_rbind(data.frame(a = hms(1)), data.frame(a = 2))$a")

add("sub1", "hms(1:3)[2]"); add("sub2", "hms(1:3)[[2]]"); add("sub3", "hms(1:3)[-1]"); add("sub4", "hms(1:3)[c(TRUE, FALSE)]")
add("sub5", "hms(1:3)[5]"); add("sub6", "hms(1:3)[[5]]"); add("sub7", "hms(c(a = 1, b = 2))['a']"); add("sub8", "hms(1:3)[0]")
add("sub9", "hms(c(a = 1, b = 2))[['a']]"); add("sub10", "hms(1:3)[NA]"); add("sub11", "head(hms(1:3), 2)"); add("sub12", "tail(hms(1:3), 2)")
add("sub13", "hms(1:3)[[2:3]]"); add("sub14", "hms(1:3)[[NA]]")
add("assign1", "{x <- hms(1:3); x[2] <- 10; x}"); add("assign2", "{x <- hms(1:3); x[2] <- hms(10); x}")
add("assign3", "{x <- hms(1:3); x[2] <- as.difftime(1, units='mins'); x}"); add("assign4", "{x <- hms(1:3); x[2] <- NA; x}")
add("assign5", "{x <- hms(1:3); x[] <- 7; x}"); add("assign6", "{x <- hms(1:3); x[2] <- '00:00:09'; x}")
add("assign7", "{x <- hms(1:3); x[2] <- 'foo'; x}"); add("assign8", "{x <- hms(1:3); x[5] <- 1; x}")
add("assign9", "{x <- hms(1:3); x[[2]] <- 10; x}"); add("assign10", "{x <- hms(1:3); x[2:3] <- c(7, 8); x}")
add("assign11", "{x <- hms(1:3); x[2] <- TRUE; x}"); add("assign12", "{x <- hms(1:3); x[2] <- as.POSIXct('2026-01-01 01:00:00', tz = 'UTC'); x}")
add("assign13", "{x <- hms(1:3); x[c(TRUE, FALSE, TRUE)] <- 0; x}"); add("assign14", "{x <- hms(1:3); x[0] <- 1; x}")
add("assign15", "{x <- hms(1:3); names(x) <- c('a', 'b', 'c'); x}"); add("assign16", "{x <- hms(1:3); x[4] <- hms(1); x}")
add("assign17", "{x <- hms(1:3); x[2] <- 1.5; x}"); add("assign18", "{x <- hms(1:3); x[2] <- Sys.Date(); x}")
add("units_set", "{x <- hms(1); units(x) <- 'mins'; x}"); add("units_set2", "{x <- hms(1); units(x) <- 'secs'; x}")
add("units_get", "units(hms(1))")
add("seq1", "seq(hms(1), hms(3))"); add("seq2", "seq(hms(0), hms(10), by = hms(5))")
add("seq3", "seq(hms(0), hms(120), by = as.difftime(1, units = 'mins'))"); add("seq4", "seq(hms(0), hms(4), length.out = 3)")
add("seq5", "seq(hms(1), 3)"); add("seq6", "seq(hms(1), hms(3), by = 1)"); add("seq7", "seq(hms(), hms(3))")
add("seq8", "seq(hms(0), hms(10), by = hms(-5))"); add("seq9", "seq(hms(10), hms(0), by = hms(-5))"); add("seq10", "seq(hms(1), hms(3), length.out = 2)")
add("seq11", "seq(hms(1))"); add("seq12", "seq(hms(1), by = hms(1), length.out = 3)"); add("seq13", "seq(1, hms(3))")
add("seq14", "seq(hms(0), hms(1), by = 0.25)"); add("seq15", "seq_along(hms(1:3))"); add("seq16", "seq(hms(3), hms(1))")
add("seq17", "seq(hms(0), hms(10), along.with = 1:3)"); add("seq18", "seq(hms(0), hms(10), by = hms(5), length.out = 2)")
add("rev_seq", "rev(seq(hms(1), hms(3)))")
add("is_na", "is.na(hms(c(1, NA)))"); add("anyna", "anyNA(hms(c(1, NA)))"); add("length", "length(hms(1:3))")
add("identical", "identical(hms(1), hms(1))"); add("all_equal", "all.equal(hms(1), hms(1 + 1e-10))")
add("ifelse", "ifelse(TRUE, hms(1), hms(2))"); add("which", "which(hms(1:3) > hms(1))"); add("in", "hms(1) %in% hms(1:2)")
add("match", "match(hms(2), hms(1:3))"); add("table", "capture.output(print(table(hms(c(1, 1, 2)))))")
add("cut", "cut(hms(1:4), 2)"); add("split", "split(hms(1:4), c(1, 1, 2, 2))"); add("lapply", "lapply(hms(1:2), class)")
add("sapply", "sapply(hms(1:2), function(x) x)"); add("vapply", "vapply(hms(1:2), as.numeric, 1)"); add("unlist", "unlist(list(hms(1), hms(2)))")
add("do_call_c", "do.call(c, list(hms(1), hms(2)))"); add("Reduce", "Reduce(`+`, hms(1:3))"); add("ordered", "sort(hms(c(3, 1, 2)), decreasing = TRUE)")
add("paste", "paste(hms(3661))"); add("paste0", "paste0('t=', hms(c(1, 3661)))"); add("sprintf", "sprintf('%s', hms(3661))")
add("cat", "capture.output(cat(hms(3661), '\n'))"); add("toString", "toString(hms(1:2))"); add("format_w", "format(hms(1), width = 20)")
add("format_j", "format(hms(c(1, 3601)), justify = 'left')"); add("format_nsmall", "format(hms(1.5), nsmall = 3)")
add("format_big", "format(hms(c(1, 3600000)))"); add("print_digits", "print(hms(1.123456789), digits = 3)")
add("names_keep", "names(hms(c(a = 1)))"); add("dim", "dim(hms(1:3))"); add("t", "t(hms(1:3))"); add("matrix", "matrix(hms(1:4), 2)")
add("array_class", "class(matrix(hms(1:4), 2))"); add("as_vec", "as.vector(hms(1:2))"); add("as_list", "as.list(hms(1:2))")
add("str_class", "class(hms(1))"); add("inherits", "inherits(hms(1), 'difftime')"); add("oldClass", "oldClass(hms(1))")
add("is_numeric", "is.numeric(hms(1))"); add("mode", "mode(hms(1))"); add("storage", "storage.mode(hms(1))")
add("ptype_df", "vctrs::vec_ptype_show(hms(1))")
add("lubridate_like", "as.numeric(as.POSIXct('2026-12-14 13:26:05', tz = 'UTC')) %% 86400")
add("cmp_chr", "hms(1) == '00:00:01'"); add("cmp_chr2", "hms(1) < '00:00:02'")
add("cmp_na", "hms(NA) == hms(1)"); add("max_empty", "suppressWarnings(max(hms()))")
add("all_eq_df", "all.equal(data.frame(a = hms(1)), data.frame(a = hms(2)))")
add("dput", "capture.output(dput(hms(c(1, 2.5))))"); add("deparse", "deparse(hms(1))")
add("saveRDS", "{f <- tempfile(); saveRDS(hms(1:2), f); readRDS(f)}")
add("serialize", "unserialize(serialize(hms(1:2), NULL))")
add("write_csv", "{f <- tempfile(); write.csv(data.frame(a = hms(c(1, 3601))), f); readLines(f)}")
add("read_back", "{f <- tempfile(); write.csv(data.frame(a = hms(c(1, 3601))), f, row.names = FALSE); read.csv(f)$a}")
add("as_hms_read", "as_hms(read.csv(text = 'a\n01:02:03\n04:05:06')$a)")
add("deprecated1", "suppressWarnings(as.hms(1))"); add("deprecated2", "suppressWarnings(is.hms(hms(1)))")
add("deprecated_warn", "tryCatch(as.hms(1), warning = function(w) 'warned')")


add("hms_nonconsec3", "hms(seconds = 1, minutes = 1, days = 1)")
add("hms_nonconsec4", "hms(seconds = 1, hours = 1, days = 1)")
for (nm in c("a", "b", "c", "d", "e", "f", "g", "h")) NULL
cases <- list(
  a = "c(1, 3601, -65, NA, 0.5)", b = "c(3600, 7200)", c = "c(0, 0)", d = "c(-0.5, 0.25)",
  e = "c(1e-7, 2)", f = "c(360000, 5)", g = "c(NA, NA, 61)", h = "c(86400, 90061.123456)",
  i = "c(-3601, 5)", j = "c(59.9999999, 1)", k = "c(0.000001, NA)", l = "c(100, NA, 3600000.5)",
  m = "c(NA, 3600)", n = "c(NA, 3600.5, 7200)", o = "c(1, 2, 3)", p = "c(-1, -2)", q = "NA_real_"
)
for (nm in names(cases)) {
  add(paste0("tibx_", nm), sprintf("capture.output(print(tibble(x = hms(%s))))", cases[[nm]]))
  add(paste0("shaft_", nm), sprintf("capture.output(print(pillar::pillar_shaft(hms(%s))))", cases[[nm]]))
  add(paste0("col_", nm), sprintf("{op <- options(cli.num_colors = 256L, crayon.enabled = TRUE); r <- capture.output(print(tibble(x = hms(%s)))); options(op); r}", cases[[nm]]))
  add(paste0("colshaft_", nm), sprintf("{op <- options(cli.num_colors = 256L, crayon.enabled = TRUE); r <- unclass(format(pillar::pillar_shaft(hms(%s)), width = 30)); options(op); r}", cases[[nm]]))
  add(paste0("chrx_", nm), sprintf("as.character(hms(%s))", cases[[nm]]))
  add(paste0("fmtx_", nm), sprintf("format(hms(%s))", cases[[nm]]))
}
add("glimpse", "capture.output(tibble::glimpse(tibble(x = hms(c(1, 3601)))))")
add("tibble_wide", "capture.output(print(tibble(a = hms(1:3), b = hms(hours = 1:3), c = hms(c(0.5, NA, 61)))))")
add("tibble_nrow0", "capture.output(print(tibble(x = hms())))")


set.seed(42)
gen <- function() {
  n <- sample(1:6, 1)
  kind <- sample(1:6, 1)
  x <- switch(kind,
    round(runif(n, -100, 100), sample(0:7, 1)),
    round(runif(n, 0, 90000), sample(0:7, 1)),
    round(runif(n, -4e6, 4e6), sample(0:7, 1)),
    sample(c(0, 1, 59, 60, 61, 3599, 3600, 3601, 86399, 86400), n, replace = TRUE) + sample(c(0, .5, .25, 1e-6, 1e-7, .1, .123456, .9999999), n, replace = TRUE),
    rnorm(n, 0, 1e4),
    rexp(n, 1/1000)
  )
  if (runif(1) < .3) x[sample(n, 1)] <- NA
  x
}
for (i in 1:2500) {
  x <- gen(); code <- paste(deparse(x, control = "digits17"), collapse = "")
  add(paste0("fz_chr_", i), sprintf("as.character(hms(%s))", code))
  add(paste0("fz_fmt_", i), sprintf("format(hms(%s))", code))
  if (i <= 800) {
    add(paste0("fz_tib_", i), sprintf("capture.output(print(tibble(x = hms(%s))))", code))
    add(paste0("fz_col_", i), sprintf("{op <- options(cli.num_colors = 256L, crayon.enabled = TRUE); r <- capture.output(print(tibble(x = hms(%s)))); options(op); r}", code))
    d <- sample(-5:6, 1)
    add(paste0("fz_rnd_", i), sprintf("round_hms(hms(%s), digits = %d)", code, d))
    add(paste0("fz_cel_", i), sprintf("ceiling_hms(hms(%s), digits = %d)", code, d))
    add(paste0("fz_arith_", i), sprintf("hms(%s) * 1.5 - hms(1)", code))
    add(paste0("fz_ct_", i), sprintf("as.POSIXct(hms(%s))", code))
    add(paste0("fz_back_", i), sprintf("as_hms(as.character(hms(abs(%s))))", code))
  }
}

add("empty_shaft", "unclass(pillar::pillar_shaft(hms()))")
add("empty_shaft_fmt", "format(pillar::pillar_shaft(hms()), width = 10)")
add("empty_tibble", "capture.output(print(tibble(x = hms())))")
add("seq_len", "seq(hms(1), length.out = 3)")
add("seq_by_len", "seq(hms(1), by = hms(2), length.out = 3)")
add("hms_chr0", "hms(seconds = character())")
add("parse_ampm", "parse_hms('01:02:03 PM')")
add("cmp_chr", "hms(1) < '00:00:02'")
add("div_class", "class(hms(10) / 2)")
add("plus_class", "class(hms(10) + 1)")
add("hms_nan_rep", "rep(hms(NA), 2)")

run <- function(code) {
  warns <- character()
  val <- withCallingHandlers(
    tryCatch(eval(parse(text = code), globalenv()), error = function(e) structure(conditionMessage(e), class = "ERR")),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") },
    message = function(m) { warns <<- c(warns, paste0("MSG:", conditionMessage(m))); invokeRestart("muffleMessage") })
  if (inherits(val, "ERR")) return(list(err = as.character(unclass(val)), warns = warns))
  prt <- tryCatch(capture.output(print(val)), error = function(e) paste("PRINTERR", conditionMessage(e)))
  dep <- tryCatch(paste(deparse(val, control = c("keepNA", "keepInteger", "niceNames", "showAttributes")), collapse = " "), error = function(e) "DEPARSEERR")
  list(class = class(val), print = prt, deparse = dep, warns = warns)
}
res <- lapply(E, run)
saveRDS(res, out)
cat(lib, length(res), "expressions\n")
