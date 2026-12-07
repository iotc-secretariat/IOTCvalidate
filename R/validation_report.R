#' Write a single-page HTML validation report
#'
#' @param result A result returned by [validate_form_3DA()].
#' @param output_file Path for the HTML report.
#'
#' @return The output path, invisibly.
#' @export
validation_report <- function(
	result,
	output_file = "validation_report.html"
) {

	status <- if (isTRUE(result$valid)) {
		"VALID"
	} else {
		"INVALID"
	}

	findings <- as.data.frame(result$findings)
	severities <- c("ERROR", "WARNING", "NOTE")
	severity_labels <- c(
		ERROR = "Errors",
		WARNING = "Warnings",
		NOTE = "Notes"
	)
	severity_counts <- vapply(
		severities,
		function(severity) sum(findings$type == severity),
		integer(1)
	)
	active_severity <- severities[which(severity_counts > 0L)[1L]]
	if (is.na(active_severity)) {
		active_severity <- "ERROR"
	}

	tab_buttons <- lapply(severities, function(severity) {
		is_active <- severity == active_severity
		htmltools::tags$button(
			type = "button",
			class = paste(
				"tab-button",
				tolower(severity),
				if (is_active) "active" else NULL
			),
			onclick = paste0(
				"openValidationTab(event, '",
				tolower(severity),
				"')"
			),
			paste0(
				severity_labels[[severity]],
				" ",
				severity_counts[[severity]]
			)
		)
	})

	tab_panels <- lapply(severities, function(severity) {
		severity_findings <- findings[findings$type == severity, , drop = FALSE]
		is_active <- severity == active_severity

		panel_content <- if (!nrow(severity_findings)) {
			htmltools::tags$p(
				class = "empty-message",
				paste("No", tolower(severity_labels[[severity]]), "were found.")
			)
		} else {
			locations <- ifelse(
				!is.na(severity_findings$excel_cell) &
					nzchar(severity_findings$excel_cell),
				paste0(
					severity_findings$sheet,
					"!",
					severity_findings$excel_cell
				),
				ifelse(
					!is.na(severity_findings$excel_row),
					paste0(
						severity_findings$sheet,
						" row ",
						severity_findings$excel_row
					),
					severity_findings$sheet
				)
			)

			rows <- lapply(seq_len(nrow(severity_findings)), function(i) {
				htmltools::tags$tr(
					htmltools::tags$td(severity_findings$rule[i]),
					htmltools::tags$td(locations[i]),
					htmltools::tags$td(severity_findings$field[i]),
					htmltools::tags$td(severity_findings$message[i])
				)
			})

			htmltools::tags$table(
				class = "findings-table",
				htmltools::tags$thead(
					htmltools::tags$tr(
						htmltools::tags$th("Rule"),
						htmltools::tags$th("Location"),
						htmltools::tags$th("Field"),
						htmltools::tags$th("Message")
					)
				),
				htmltools::tags$tbody(rows)
			)
		}

		htmltools::tags$section(
			id = tolower(severity),
			class = "tab-panel",
			style = if (is_active) "display: block;" else "display: none;",
			panel_content
		)
	})

	page <- htmltools::tags$html(
		lang = "en",

		htmltools::tags$head(
			htmltools::tags$meta(charset = "utf-8"),
			htmltools::tags$meta(
				name = "viewport",
				content = "width=device-width, initial-scale=1"
			),
			htmltools::tags$title("IOTC validation report"),
			htmltools::tags$style(htmltools::HTML("
				body {
					font-family: Arial, sans-serif;
					margin: 0;
					background: #f5f6f7;
					color: #252525;
				}
				main {
					max-width: 1100px;
					margin: 32px auto;
					padding: 0 24px;
				}
				.report-header {
					background: white;
					border: 1px solid #d8dde2;
					padding: 24px;
					margin-bottom: 24px;
				}
				h1 { margin-top: 0; }
				.status { font-weight: bold; font-size: 1.3rem; }
				.status.valid { color: #287a45; }
				.status.invalid { color: #b3261e; }
				.file-details { margin-bottom: 0; }
				.tabs {
					display: flex;
					gap: 6px;
					border-bottom: 1px solid #bfc6cc;
				}
				.tab-button {
					border: 1px solid #bfc6cc;
					border-bottom: 0;
					background: #e8ebee;
					padding: 11px 18px;
					font-size: 1rem;
					cursor: pointer;
				}
				.tab-button.active {
					background: white;
					font-weight: bold;
					position: relative;
					top: 1px;
				}
				.tab-button.error.active { color: #b3261e; }
				.tab-button.warning.active { color: #9a6500; }
				.tab-button.note.active { color: #365f7d; }
				.tab-panel {
					background: white;
					border: 1px solid #bfc6cc;
					border-top: 0;
					padding: 20px;
				}
				.findings-table {
					width: 100%;
					border-collapse: collapse;
				}
				.findings-table th,
				.findings-table td {
					border-bottom: 1px solid #dde1e4;
					padding: 9px 10px;
					text-align: left;
					vertical-align: top;
				}
				.findings-table th { background: #f0f2f4; }
				.empty-message { color: #5f666d; }
				.back-to-top {
										display: block;
					position: fixed;
					right: 24px;
					bottom: 24px;
					width: 44px;
					height: 44px;
					border: 0;
					border-radius: 50%;
					background: #365f7d;
					color: white;
					font-size: 1.4rem;
					cursor: pointer;
					box-shadow: 0 2px 8px rgba(0, 0, 0, 0.25);
				}
																	")),
			htmltools::tags$script(htmltools::HTML("
				function openValidationTab(event, tabId) {
					var panels = document.getElementsByClassName('tab-panel');
					var buttons = document.getElementsByClassName('tab-button');
					for (var i = 0; i < panels.length; i++) {
						panels[i].style.display = 'none';
					}
					for (var j = 0; j < buttons.length; j++) {
						buttons[j].classList.remove('active');
					}
					document.getElementById(tabId).style.display = 'block';
					event.currentTarget.classList.add('active');
				}

							"))
		),

		htmltools::tags$body(
			htmltools::tags$main(
				htmltools::tags$header(
					class = "report-header",
					htmltools::tags$h1("IOTC validation report"),
					htmltools::tags$p(
						class = paste("status", tolower(status)),
						status
					),
					htmltools::tags$p(
						class = "file-details",
						paste0(
							"File: ", result$file,
							" | Form: ", result$form,
							" | Version: ", result$version
						)
					)
				),
				htmltools::tags$nav(
					class = "tabs",
					tab_buttons
				),
				tab_panels
			),
			htmltools::tags$button(
				id = "back-to-top",
				type = "button",
				class = "back-to-top",
				title = "Back to top",
				onclick = "window.scrollTo({ top: 0, behavior: 'smooth' });",
				"↑"
			)
		)
	)

	htmltools::save_html(
		html = page,
		file = output_file
	)

	invisible(output_file)
}


#' Write a split HTML validation report
#'
#' Writes a summary page grouped by severity and a detailed page grouped by
#' validation rule. This format is intended for validation results containing
#' many findings.
#'
#' @param result A result returned by [validate_form_3DA()].
#' @param output_file Path for the summary HTML report.
#' @param detail_file Path for the detailed findings page.
#' @param page_size Maximum number of findings shown on each rule page.
#'
#' @return A list containing the summary and findings paths, invisibly.
#' @export
validation_report_split <- function(
	result,
	output_file = "validation_report.html",
	detail_file = file.path(dirname(output_file), "validation_report_findings.html"),
	page_size = 250L
) {

	page_size <- as.integer(page_size[1L])
	if (is.na(page_size) || page_size < 1L) {
		stop("page_size must be a positive integer", call. = FALSE)
	}

	t <- htmltools::tags
	findings <- as.data.frame(result$findings)
	findings$type <- toupper(findings$type)
	findings$rule[is.na(findings$rule) | !nzchar(findings$rule)] <-
		"UNSPECIFIED_RULE"

	severities <- c("ERROR", "WARNING", "NOTE")
	severity_labels <- c(ERROR = "Errors", WARNING = "Warnings", NOTE = "Notes")
	severity_counts <- vapply(
		severities,
		function(severity) sum(findings$type == severity),
		integer(1)
	)
	active_severity <- severities[which(severity_counts > 0L)[1L]]
	if (is.na(active_severity)) active_severity <- "ERROR"
	status <- if (isTRUE(result$valid)) "VALID" else "INVALID"

	rules <- unique(findings$rule)
	rule_ids <- tolower(gsub("[^A-Za-z0-9]+", "-", rules))
	rule_ids <- gsub("(^-|-$)", "", rule_ids)
	rule_ids[!nzchar(rule_ids)] <- "rule"
	rule_ids <- make.unique(rule_ids, sep = "-")
	names(rule_ids) <- rules
	findings$rule_id <- unname(rule_ids[findings$rule])

	sheet <- ifelse(is.na(findings$sheet), "", findings$sheet)
	findings$location <- ifelse(
		!is.na(findings$excel_cell) & nzchar(findings$excel_cell),
		paste0(sheet, "!", findings$excel_cell),
		ifelse(
			!is.na(findings$excel_row),
			paste0(sheet, " row ", findings$excel_row),
			sheet
		)
	)

	css <- "
		body{font-family:Arial,sans-serif;margin:0;background:#f5f6f7;color:#252525}
		main{max-width:1150px;margin:32px auto;padding:0 24px 70px}
		.report-header{background:white;border:1px solid #d8dde2;padding:24px;margin-bottom:24px}
		h1{margin-top:0}.status{font-weight:bold;font-size:1.3rem}
		.status.valid{color:#287a45}.status.invalid{color:#b3261e}
		.tabs{display:flex;flex-wrap:wrap;gap:6px;border-bottom:1px solid #bfc6cc}
		.tab-button{border:1px solid #bfc6cc;border-bottom:0;background:#e8ebee;padding:11px 18px;cursor:pointer}
		.tab-button.active{background:white;font-weight:bold;position:relative;top:1px}
		.tab-button.error.active{color:#b3261e}.tab-button.warning.active{color:#9a6500}.tab-button.note.active{color:#365f7d}
		.tab-panel{background:white;border:1px solid #bfc6cc;border-top:0;padding:20px}
		table{width:100%;border-collapse:collapse}th,td{border-bottom:1px solid #dde1e4;padding:9px 10px;text-align:left;vertical-align:top}
		th{background:#f0f2f4}a{color:#245b82}.report-link{display:inline-block;margin-top:18px;font-weight:bold}
		.empty-message{color:#5f666d}.pagination{display:flex;align-items:center;gap:12px;margin-top:18px}
		.pagination button{padding:7px 12px;border:1px solid #aeb5bb;background:#f0f2f4;cursor:pointer}
		.back-to-top{display:block;position:fixed;right:24px;bottom:24px;width:44px;height:44px;border:0;border-radius:50%;background:#365f7d;color:white;font-size:1.4rem;cursor:pointer;box-shadow:0 2px 8px rgba(0,0,0,.25)}
	"

	back_button <- t$button(
		type = "button",
		class = "back-to-top",
		title = "Back to top",
		onclick = "window.scrollTo({top:0,behavior:'smooth'});",
		"↑"
	)

	header <- function(title) {
		t$header(
			class = "report-header",
			t$h1(title),
			t$p(class = paste("status", tolower(status)), status),
			t$p(paste0(
				"File: ", result$file,
				" | Form: ", result$form,
				" | Version: ", result$version
			))
		)
	}

	detail_name <- basename(detail_file)
	summary_buttons <- lapply(severities, function(severity) {
		t$button(
			type = "button",
			class = paste(
				"tab-button summary-button",
				tolower(severity),
				if (severity == active_severity) "active" else NULL
			),
			onclick = paste0("openSummaryTab(event,'", tolower(severity), "')"),
			paste0(severity_labels[[severity]], " ", severity_counts[[severity]])
		)
	})

	summary_panels <- lapply(severities, function(severity) {
		x <- findings[findings$type == severity, , drop = FALSE]
		severity_rules <- unique(x$rule)
		content <- if (!length(severity_rules)) {
			t$p(class = "empty-message", paste("No", tolower(severity_labels[[severity]]), "were found."))
		} else {
			rows <- lapply(severity_rules, function(rule) {
				y <- x[x$rule == rule, , drop = FALSE]
				category <- y$category[1L]
				if (is.na(category)) category <- ""
				t$tr(
					t$td(t$a(href = paste0(detail_name, "#", y$rule_id[1L]), rule)),
					t$td(category),
					t$td(nrow(y))
				)
			})
			t$table(
				t$thead(t$tr(t$th("Rule"), t$th("Category"), t$th("Findings"))),
				t$tbody(rows)
			)
		}
		t$section(
			id = paste0("summary-", tolower(severity)),
			class = "tab-panel summary-panel",
			style = if (severity == active_severity) "display:block" else "display:none",
			content,
			t$a(class = "report-link", href = detail_name, "View all detailed findings")
		)
	})

	summary_js <- "
		function openSummaryTab(event,id){
			var p=document.getElementsByClassName('summary-panel');
			var b=document.getElementsByClassName('summary-button');
			for(var i=0;i<p.length;i++)p[i].style.display='none';
			for(var j=0;j<b.length;j++)b[j].classList.remove('active');
			document.getElementById('summary-'+id).style.display='block';
			event.currentTarget.classList.add('active');
		}
	"

	summary_page <- t$html(
		lang = "en",
		t$head(
			t$meta(charset = "utf-8"),
			t$title("IOTC validation report"),
			t$style(htmltools::HTML(css)),
			t$script(htmltools::HTML(summary_js))
		),
		t$body(
			t$main(
				header("IOTC validation report"),
				t$nav(class = "tabs", summary_buttons),
				summary_panels
			),
			back_button
		)
	)

	rule_order <- unique(findings$rule[order(match(findings$type, severities), findings$rule)])
	if (length(rule_order)) {
		rule_buttons <- lapply(seq_along(rule_order), function(k) {
			rule <- rule_order[k]
			x <- findings[findings$rule == rule, , drop = FALSE]
			t$button(
				type = "button",
				class = paste("tab-button rule-button", tolower(x$type[1L]), if (k == 1L) "active" else NULL),
				"data-target" = x$rule_id[1L],
				onclick = paste0("openRuleTab(event,'", x$rule_id[1L], "')"),
				paste0(rule, " ", nrow(x))
			)
		})

		rule_panels <- lapply(seq_along(rule_order), function(k) {
			rule <- rule_order[k]
			x <- findings[findings$rule == rule, , drop = FALSE]
			panel_id <- x$rule_id[1L]
			n_pages <- ceiling(nrow(x) / page_size)
			row_page <- ceiling(seq_len(nrow(x)) / page_size)
			rows <- lapply(seq_len(nrow(x)), function(i) {
				t$tr(
					"data-page" = row_page[i],
					style = if (row_page[i] == 1L) NULL else "display:none",
					t$td(x$location[i]),
					t$td(x$field[i]),
					t$td(x$message[i])
				)
			})
			pager <- if (n_pages > 1L) {
				t$div(
					class = "pagination",
					t$button(type = "button", onclick = paste0("changePage('", panel_id, "',-1)"), "Previous"),
					t$span(id = paste0(panel_id, "-page"), paste0("Page 1 of ", n_pages)),
					t$button(type = "button", onclick = paste0("changePage('", panel_id, "',1)"), "Next")
				)
			} else NULL
			t$section(
				id = panel_id,
				class = "tab-panel rule-panel",
				"data-current-page" = 1L,
				"data-pages" = n_pages,
				style = if (k == 1L) "display:block" else "display:none",
				t$h2(rule),
				t$p(paste0(nrow(x), " findings")),
				t$table(
					t$thead(t$tr(t$th("Location"), t$th("Field"), t$th("Message"))),
					t$tbody(rows)
				),
				pager
			)
		})
	} else {
		rule_buttons <- NULL
		rule_panels <- t$section(class = "tab-panel", t$p("No findings were reported."))
	}

	detail_js <- "
		function openRuleTab(event,id){
			var p=document.getElementsByClassName('rule-panel');
			var b=document.getElementsByClassName('rule-button');
			for(var i=0;i<p.length;i++)p[i].style.display='none';
			for(var j=0;j<b.length;j++)b[j].classList.remove('active');
			document.getElementById(id).style.display='block';
			event.currentTarget.classList.add('active');
			history.replaceState(null,'','#'+id);
		}
		function changePage(id,step){
			var p=document.getElementById(id);
			var current=parseInt(p.dataset.currentPage);
			var pages=parseInt(p.dataset.pages);
			var next=Math.max(1,Math.min(pages,current+step));
			var rows=p.querySelectorAll('tbody tr');
			for(var i=0;i<rows.length;i++)rows[i].style.display=parseInt(rows[i].dataset.page)===next?'':'none';
			p.dataset.currentPage=next;
			document.getElementById(id+'-page').textContent='Page '+next+' of '+pages;
			window.scrollTo({top:0,behavior:'smooth'});
		}
		window.addEventListener('DOMContentLoaded',function(){
			var id=window.location.hash.substring(1);
			if(!id)return;
			var b=document.querySelector('[data-target='+id+']');
			if(b)b.click();
		});
	"

	summary_name <- basename(output_file)
	detail_page <- t$html(
		lang = "en",
		t$head(
			t$meta(charset = "utf-8"),
			t$title("IOTC detailed validation findings"),
			t$style(htmltools::HTML(css)),
			t$script(htmltools::HTML(detail_js))
		),
		t$body(
			t$main(
				header("Detailed validation findings"),
				t$a(class = "report-link", href = summary_name, "Back to validation summary"),
				t$nav(class = "tabs", rule_buttons),
				rule_panels
			),
			back_button
		)
	)

	htmltools::save_html(summary_page, output_file)
	htmltools::save_html(detail_page, detail_file)
	invisible(list(summary = output_file, findings = detail_file))
}
