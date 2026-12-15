test_that(
	"glr_init creates a library with types intact",
	{
		path <- tempfile("glr-")
		on.exit(unlink(path, recursive = TRUE))

		lib <- glr_init(path)
		expect_s3_class(lib, "glr_library")
		expect_true(all(dir.exists(file.path(path, c("pdfs", "supp", "scans", "notes", "bib")))))

		lib2 <- glr_open(path)
		expect_equal(
			lapply(lib2$papers, class),
			lapply(papers_proto(), class)
		)
		expect_equal(
			lapply(lib2$edges, class),
			lapply(edges_proto(), class)
		)
	}
)

test_that(
	"glr_init refuses a non-empty directory",
	{
		path <- tempfile("glr-")
		on.exit(unlink(path, recursive = TRUE))
		dir.create(path)
		file.create(file.path(path, ".hidden"))
		expect_error(glr_init(path), "not empty")
	}
)
