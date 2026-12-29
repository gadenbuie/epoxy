# test_that()

describe("epoxy_use_chunk()", {
	it("can be called in an R chunk", {
		expect_equal(
			render_rmd(test_path("rmds", "use-chunk_chunk.Rmd")),
			c(
				"one followed by two",
				"",
				"three followed by four"
			)
		)
	})

	it("uses `.data` in the expected order", {
		res <- render_rmd(test_path("rmds", "use-chunk_chunk-opts.Rmd"))

		# uses the chunk option of the epoxy chunk
		expect_equal(res[1], "three followed by four")

		# uses the `.data` argument of `epoxy_use_chunk()`
		expect_equal(res[3], "five followed by six")

		# uses the `.data` argument even if the chunk has a `.data` option
		expect_equal(res[5], "seven followed by eight")

		# uses the `.data` chunk option if the argument isn't provided
		expect_equal(res[7], "nine followed by ten")

		# inline chunks fall back to the template chunks' .data option
		expect_equal(res[9], "three followed by four")
	})

	it("picks the correct default transformer function", {
		epoxy_transform_set(epoxy_transform_bold, engine = "md")
		epoxy_transform_set(epoxy_transform_italic, engine = "html")
		epoxy_transform_set(epoxy_transform_code, engine = "latex")
		on.exit({
			epoxy_transform_set(NULL)
		})

		picked_md <- NULL
		picked_html <- NULL
		picked_latex <- NULL

		render_basic_rmd(
			"```{epoxy md}",
			"{picked_md <- epoxy_default_transformer(); 'ignore'}",
			"```",
			"```{epoxy_html html}",
			"{{ picked_html <- epoxy_default_transformer(); 'ignore' }}",
			"```",
			"```{epoxy_latex latex}",
			"<< picked_latex <- epoxy_default_transformer(); 'ignore' >>",
			"```",
			"```{r}",
			"epoxy_use_chunk(label = 'md')",
			"epoxy_use_chunk(label = 'html')",
			"epoxy_use_chunk(label = 'latex')",
			"```"
		)

		# transformers are wrapped to pin their engine, so compare behavior
		apply_transformer <- function(transformer) {
			transformer("'word'", rlang::new_environment())
		}

		expect_equal(
			apply_transformer(picked_md),
			apply_transformer(epoxy_transform_bold())
		)
		expect_equal(
			apply_transformer(picked_html),
			apply_transformer(with_epoxy_engine("html", epoxy_transform_italic()))
		)
		expect_equal(
			apply_transformer(picked_latex),
			apply_transformer(with_epoxy_engine("latex", epoxy_transform_code()))
		)
	})

	it("still renders a template chunk with eval = FALSE", {
		res <- render_basic_rmd(
			"```{r setup, include=FALSE}",
			"library(epoxy)",
			"```",
			"```{epoxy chunk-template, eval = FALSE}",
			"Hello {name}!",
			"```",
			"```{r echo=FALSE}",
			"epoxy_use_chunk(label = 'chunk-template', .data = list(name = 'Ann'))",
			"```"
		)

		expect_equal(res, "Hello Ann!")
	})

	it("throws for bad labels", {
		expect_error(epoxy_use_chunk(label = 27))
		expect_error(epoxy_use_chunk(label = c("bad", "label")))
		expect_error(epoxy_use_chunk(label = NULL))
	})

	it("throws for unknown labels", {
		render_basic_rmd(
			"```{r}",
			"expect_error(epoxy_use_chunk(label = 'bad-label'))",
			"```"
		)
	})
})

describe("epoxy_use_file()", {
	template <- test_path("rmds", "use-file_example-1.md")
	template <- normalizePath(template)

	data1 <- list(one = "first", two = "second", three = "third")
	data2 <- list(one = "apple", two = "banana", three = "mango")

	it("reads from a file", {
		expect_equal(
			epoxy_use_file(data1, template),
			knitr::asis_output("first then second then third")
		)
		expect_equal(
			epoxy_use_file(data2, template),
			knitr::asis_output("apple then banana then mango")
		)
	})

	it("works inside an Rmd", {
		rmd_res <- render_basic_rmd(
			"```{r echo=FALSE}",
			"epoxy_use_file(data1, template)",
			"```"
		)

		expect_equal(
			rmd_res,
			"first then second then third"
		)

		rmd_res2 <- render_basic_rmd(
			"```{r echo=FALSE, .data = data2}",
			"epoxy_use_file(file = template)",
			"```"
		)

		expect_equal(
			rmd_res2,
			"apple then banana then mango"
		)
	})

	it("allows .data to be defined in the yaml header", {
		template <- test_path("rmds", "use-file_example-2.md")

		expect_equal(
			epoxy_use_file(file = template),
			knitr::asis_output("one fish, two fish, red fish, blue fish")
		)

		expect_equal(
			epoxy_use_file(
				.data = list(one = "one", two = "two", three = "red", four = "blue"),
				file = template
			),
			knitr::asis_output("one, two, red, blue")
		)
	})

	it("sets html engine via engine yaml option", {
		template_html <- test_path("rmds", "use-file_html.md")

		expect_equal(
			epoxy_use_file(
				.data = list(
					link = "https://example.com",
					text = "example link"
				),
				file = template_html
			),
			knitr::asis_output("<a href=\"https://example.com\">example link</a>")
		)
	})

	it("sets latex engine via engine yaml option", {
		template_latex <- test_path("rmds", "use-file_latex.md")

		expect_equal(
			epoxy_use_file(
				.data = list(
					link = "https://example.com",
					text = "example link"
				),
				file = template_latex
			),
			knitr::asis_output("\\href{https://example.com}{example link}")
		)
	})

	it("sets mustache engine via engine yaml option", {
		template_mustache <- tempfile(fileext = ".mustache")
		on.exit(unlink(template_mustache))

		writeLines(
			c("---", "engine: mustache", "---", "", "Hello {{name}}!"),
			template_mustache
		)

		expect_equal(
			epoxy_use_file(.data = list(name = "Ann"), file = template_mustache),
			knitr::asis_output("Hello Ann!")
		)
	})

	it("renders a mustache file template once per row of a data frame", {
		template_mustache <- tempfile(fileext = ".mustache")
		on.exit(unlink(template_mustache))

		writeLines(
			c("---", "engine: mustache", "---", "", "- {{name}}"),
			template_mustache
		)

		expect_equal(
			epoxy_use_file(
				.data = data.frame(name = c("Ann", "Bob")),
				file = template_mustache
			),
			knitr::asis_output("- Ann\n- Bob")
		)
	})

	it("returns the template unrendered when eval = FALSE", {
		f <- tempfile(fileext = ".md")
		on.exit(unlink(f))
		writeLines("Hello {name}!", f)

		expect_equal(
			epoxy_use_file(file = f, .data = list(name = "Ann"), eval = FALSE),
			knitr::asis_output("Hello {name}!")
		)

		# `eval = FALSE` is applied before the engine is chosen, so it also
		# applies to the mustache engine
		f_mustache <- tempfile(fileext = ".mustache")
		on.exit(unlink(f_mustache))
		writeLines(
			c("---", "engine: mustache", "---", "", "Hello {{name}}!"),
			f_mustache
		)

		expect_equal(
			epoxy_use_file(
				file = f_mustache,
				.data = list(name = "Ann"),
				eval = FALSE
			),
			knitr::asis_output("Hello {{name}}!")
		)
	})

	it("renders the template when eval = TRUE", {
		f <- tempfile(fileext = ".md")
		on.exit(unlink(f))
		writeLines("Hello {name}!", f)

		expect_equal(
			epoxy_use_file(file = f, .data = list(name = "Ann"), eval = TRUE),
			knitr::asis_output("Hello Ann!")
		)
	})

	it("still renders a template file with eval: false in the yaml header", {
		template <- tempfile(fileext = ".md")
		on.exit(unlink(template))

		writeLines(
			c("---", "eval: false", "---", "", "Hello {name}!"),
			template
		)

		expect_equal(
			epoxy_use_file(file = template, .data = list(name = "Ann")),
			knitr::asis_output("Hello Ann!")
		)
	})

	it("works without a yaml header", {
		template_no_header <- test_path("rmds", "use-file_example-no-yaml.md")

		expect_equal(
			epoxy_use_file(
				.data = list(
					one = "first",
					two = "second",
					three = "third",
					four = "fourth"
				),
				file = template_no_header
			),
			knitr::asis_output("first, second, third, fourth")
		)
	})

	it("errors when the file doesn't exist", {
		expect_error(epoxy_use_file(file = "bad-file.md"))
	})

	it("errors when the file is essentially empty", {
		tmpfile <- tempfile(fileext = ".md")
		on.exit(unlink(tmpfile))

		writeLines(c("", "  ", "\t\t", ""), tmpfile)
		expect_error(epoxy_use_file(file = tmpfile))
	})

	it("allows the user to set the engine from the fn call", {
		tmpl <- test_path("rmds", "use-file_html.md")
		expect_equal(
			epoxy_use_file(file = tmpl, engine = "epoxy"),
			knitr::asis_output(
				gsub(
					"}}",
					"}",
					gsub(
						"{{",
						"{",
						read_body_without_yaml(tmpl),
						fixed = TRUE
					),
					fixed = TRUE
				)
			)
		)
	})
})

test_that("epoxy_use_template() renders mustache templates", {
	for (engine in c("mustache", "whisker")) {
		expect_equal(
			as.character(
				epoxy_use_template(
					"Hello {{name}}!",
					list(name = "Ann"),
					engine = engine
				)
			),
			"Hello Ann!"
		)
	}
})

test_that("epoxy_use_template() falls back to epoxy() for unknown engines", {
	expect_warning(
		res <- epoxy_use_template(
			"Hi {name}!",
			list(name = "Ann"),
			engine = "nope"
		),
		"Unexpected engine"
	)
	expect_equal(as.character(res), "Hi Ann!")
})
