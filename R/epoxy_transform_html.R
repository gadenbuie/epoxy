#' Concise syntax for expressions inside HTML elements
#'
#' @description
#' `epoxy_transform_html()` provides a
#' [pug](https://www.pughtml.com/)-like syntax for expressions in
#' HTML that are wrapped in HTML elements.
#'
#' ## Syntax
#'
#' You can specify the HTML element and its `id` and `class` into which the
#' text of the expression will be placed. The template is to specify the element
#' using the syntax below, followed by the R expression, separated by a space:
#'
#' ```
#' {{ [<element>][#<id> | .<class>...] expr }}
#' ```
#'
#' For example, to place the expression in a `<li>` element with `id = "food"`
#' and `class = "fruit"`, you could write
#'
#' ```
#' {{ li#food.fruit fruit_name }}
#' ```
#'
#' Each item in the HTML template is optional:
#'
#' 1. If a specific HTML element is desired, the element name must be first. If
#'    no element is specified, the default as set by the `element` argument of
#'    [epoxy_transform_html()] will be used.
#'
#' 2. IDs are specified using `#<id>` and only one ID may be present
#'
#' 3. Classes are written using `.<class>` and as many classes as desired are
#'    allowed.
#'
#' The element name is matched at the very start of the expression, so an
#' expression that starts with an HTML element name, such as `a`, `p`, `i`,
#' `data`, `time` or `var`, is read as markup. However, an element name
#' followed by an R operator is read as code instead, so expressions like
#' `{{ data * 2 }}` and `{{ a + b }}` work as expected.
#'
#' To render an expression that starts with an element name as a value rather
#' than markup, wrap the expression in parentheses or braces:
#'
#' ```
#' {{ (data * 2) }}
#' {{ {data * 2} }}
#' ```
#'
#' Conversely, if you want markup whose item starts with an operator, wrap the
#' item in parentheses:
#'
#' ```
#' {{ a (+ b) }}
#' ```
#'
#' If the expression is a vector, the same element container will be used for
#' each item in the vector.
#'
#' Finally, if the expression returns HTML, it will be escaped by default. You
#' can either use [htmltools::HTML()] to mark it as safe HTML in R, or you can
#' write `!!expr` in the inline markup: `{{ li#food.fruit !!fruit_name }}`.
#'
#' @examples
#' epoxy_html("<ul>{{ li letters[1:3] }}</ul>")
#' epoxy_html("<ul>{{ li.alpha letters[1:3] }}</ul>")
#' epoxy_html("<ul>{{ li#my-letter letters[7] }}</ul>")
#'
#' # The default element is used if no element is directly requested
#' epoxy_html("My name starts with {{ .name-letter letters[7] }}")
#'
#' epoxy_html(
#' 	"{{ h3#title title }}",
#' 	title = "Epoxy for HTML"
#' )
#'
#' # If your replacement text contains HTML, it's escaped by default.
#' hello <- "<strong>Hi there!</strong>"
#' epoxy_html("{{ hello }}")
#'
#' # You can use !! inline to mark the text as safe HTML...
#' epoxy_html("{{ !!hello }}")
#' epoxy_html("{{ button !!hello }}")
#'
#' # ...or you can use htmltools::HTML() to mark it as safe HTML in R.
#' hello <- htmltools::HTML("<strong>Hi there!</strong>")
#' epoxy_html("{{ hello }}")
#'
#' @param class `[character()]`\cr Additional classes to be added to the inline
#'   HTML element.
#' @param element `[character()`\cr The default HTML element tag name to be used
#'   when an element isn't specified in the expression.
#' @param collapse `[logical(1)]`\cr If `TRUE`, transformed HTML outputs will be
#'   collapsed into a single character string. This is helpful when you're
#'   including the value of a vector within an outer HTML tag. Use `collapse =
#'   FALSE` to return a vector of HTML character strings instead, which follows
#'   what you'd typically expect from `glue::glue()`, i.e. when you want to
#'   repeat the outer wrapping text for each element of the vector.
#'
#' @inheritParams epoxy_transform_inline
#' @inherit epoxy_transform params return
#'
#' @seealso Used by default in [epoxy_html()]
#' @family epoxy's glue transformers
#' @export
epoxy_transform_html <- function(
	class = NULL,
	element = "span",
	collapse = TRUE,
	transformer = glue::identity_transformer
) {
	function(text, envir) {
		'!DEBUG html {text: "`text`"}'

		if (grepl(epoxy_transform_inline_regex("@"), text, perl = TRUE)) {
			return(transformer(text, envir))
		}

		markup <- parse_html_markup(text)

		text <- transformer(markup$item, envir)
		if (inherits(text, "html")) {
			markup$as_html <- TRUE
		}

		is_bare_item <- identical(names(markup), c("item", "as_html"))
		if (is_bare_item) {
			# regular glue text, no added html markup
			if (!markup$as_html) {
				text <- escape_html(text)
			}
			return(text)
		}

		tag_name <- markup$element
		if (is.null(tag_name)) {
			tag_name <- element
		}

		html <- lapply(text, function(x) {
			if (markup$as_html) {
				x <- htmltools::HTML(x)
			}
			htmltools::tag(
				tag_name,
				list(class = class, class = markup$class, id = markup$id, x),
				.noWS = c("inside", "outside")
			)
		})

		if (!isTRUE(collapse)) {
			# Return a vector of html character strings
			return(html_chr(vapply(html, format, character(1))))
		}

		# otherwise, collapse length-1 html tags into a single character string
		out <-
			if (length(html) == 1) {
				html[[1]]
			} else {
				htmltools::tagList(html)
			}

		html_chr(out)
	}
}

html_chr <- function(x) {
	if (!is.character(x)) {
		x <- format(x)
	}
	class(x) <- c("html", class(x))
	x
}

parse_html_markup <- function(x) {
	x_og <- x
	x <- trimws(x)
	n_spaces <- str_count(x, " ")

	if (n_spaces == 0) {
		return(parse_placeholder(x))
	}

	# pug-like syntax starts with # (id), . (class), or element name
	has_el_syntax <-
		substr(x, 1, 1) %in% c("#", "%", ".") || grepl(html_element_rgx(), x)

	if (!has_el_syntax) {
		return(parse_placeholder(x))
	}

	if (starts_with_operator(x)) {
		return(parse_placeholder(x))
	}

	x <- strsplit(x, " ")[[1]]
	item_id <- paste(x[-1], collapse = " ")

	rgx_markup <- "(([#%. ]|^)[[:alnum:]_-]+)"
	m <- str_extract_all(x[1], rgx_markup)[[1]]

	out <- parse_placeholder(item_id)

	if (!length(m)) {
		# should have been caught but just in case
		return(out)
	}

	for (m_part in m) {
		if (grepl("^[.]", m_part)) {
			out$class <- c(out$class, sub("^[.]", "", m_part))
		} else if (grepl("^[#%]", m_part)) {
			this_id <- sub("^[#%]", "", m_part)
			if (!is.null(out$id)) {
				rlang::abort(c(
					"Multiple IDs were specified, please specify only one ID.",
					i = out$id,
					x = this_id
				))
			}
			out$id <- this_id
		} else {
			if (!is.null(out$element)) {
				rlang::abort(
					"Multiple elements were specified, please specify only one element."
				)
			}
			if (!m_part %in% names(htmltools::tags)) {
				rlang::abort(glue::glue("Unknown tag used in markup: `{m_part}`"))
			}
			out$element <- m_part
		}
	}

	if (!is.null(out$class)) {
		out$class <- paste(out$class, collapse = " ")
	}

	keep_names <- c("item", "element", "class", "id", "as_html")
	out <- out[intersect(keep_names, names(out))]

	out
}

parse_placeholder <- function(x) {
	as_html <- grepl("^!!", x)
	list(
		item = sub("^!!", "", x),
		as_html = as_html
	)
}

# Markup syntax whose first token is a valid R name followed by an R operator is
# read as an R expression instead, e.g. `data * 2` or `a + b`. Markup led by an
# id or class (`#id`, `%id`) or by a hyphenated class name (`.name-letter`) never
# passes the name test, so it stays markup.
starts_with_operator <- function(x) {
	parts <- regmatches(x, regexec("^([^ ]+) +(.+)$", trimws(x), perl = TRUE))[[
		1
	]]
	if (length(parts) < 3) {
		return(FALSE)
	}

	first <- parts[2]
	rest <- parts[3]
	is_r_name <- nzchar(first) &&
		grepl("^([[:alpha:]]|[.][[:alpha:]_])", first, perl = TRUE) &&
		identical(make.names(first), first)
	if (!is_r_name) {
		return(FALSE)
	}

	# `!` alone isn't an operator here: `!!` marks safe HTML in markup
	# (`a !!x`) and `!x` can be the item itself. `(` and `{` are excluded because
	# they can start a valid item and are the escape hatch for markup items that
	# start with an operator (`a (+ b)`).
	grepl("^(!=|[+*/^<>=&|%:~?$@\\[-])", rest, perl = TRUE)
}

html_element_rgx <- function() {
	rgx <- paste(names(htmltools::tags), collapse = "|")
	element <- sprintf("(%s)([#%%.][[:alnum:]_-]*)* ", rgx)
	# A word that only starts like an element is a misspelled element if another
	# word follows, e.g. `spn x`. Otherwise it is R code, e.g. `price * 2`.
	# The trailing `(!!|[[:alpha:].])` is a heuristic: a typo followed by
	# something that can't start an item, such as `spn (x)` or `spn 1`, is left
	# as R code and fails when the glue expression is evaluated.
	misspelled <- sprintf(
		"(%s)[#%%.[:alnum:]_-]*[[:alnum:]_] +(!!|[[:alpha:].])",
		rgx
	)
	sprintf("^(%s|%s)", element, misspelled)
}
