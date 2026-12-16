test_that("glr_init completes an existing folder and glr_open reads library.bib", {
	path <- local_library()
	lib <- suppressMessages(glr_init(path))

	expect_setequal(lib$entries$key, c("Krumsiek_2011", "Gelman_1997", "Other_2000"))
	expect_identical(lib$entries$openalex[lib$entries$key == "Other_2000"], "W1")
	expect_identical(lib$entries$doi[lib$entries$key == "Krumsiek_2011"], "10.1186/1752-0509-5-21")
	expect_identical(lib$status$read_status, rep("unread", 3L))
	expect_true(file.exists(file.path(path, "status.csv")))

	file.create(file.path(path, "pdfs", "Chen_2022.pdf"))
	suppressMessages(expect_warning(glr_open(path), "Chen_2022"))
})

test_that("glr_open errors on duplicate keys", {
	path <- local_library(c(test_bib, "", "@misc{Gelman_1997, title = {Again}, year = {1997}}"))
	expect_error(suppressMessages(glr_open(path)), "Duplicate keys")
})

test_that("glr_set updates and saves reading state", {
	path <- local_library()
	lib <- suppressMessages(glr_open(path))
	lib <- glr_set(lib, "Gelman_1997", read_status = "read", priority = 1)

	reopened <- suppressMessages(glr_open(path))
	expect_identical(reopened$status$read_status[reopened$status$key == "Gelman_1997"], "read")
	expect_error(glr_set(lib, "Nope_1900", read_status = "read"), "Not in")
})
