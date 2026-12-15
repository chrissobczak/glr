test_that(
	"glr_oa2bib returns entries named by ID",
	{
		local_mocked_bindings(
			openalex_fetch_input = function(x){
				list(
					list(
						id = "https://openalex.org/W1",
						display_name = "T",
						publication_year = 2000L,
						authorships = list(
							list(
								author = list(
									display_name = "Ada Lovelace"
								)
							)
						)
					)
				)
			}
		)
		bibs <- glr_oa2bib("W1")
		expect_named(bibs, "W1")
		expect_match(bibs[["W1"]], "^@misc\\{Lovelace_2000,")
	}
)
