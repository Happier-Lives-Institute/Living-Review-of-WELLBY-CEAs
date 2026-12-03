#~############################################################################~#
# The PDF ----
#~############################################################################~#
# Overleaf builds its own copy; this is for running the whole thing locally.

build_report_pdf <- function(tex = "report.tex") {

    if (!nzchar(Sys.which("latexmk")) && !tinytex::is_tinytex()) {
        message("No LaTeX found, skipping report.pdf")
        return(invisible(NULL))
    }

    tinytex::latexmk(tex, engine = "pdflatex")
    message("Written: ", sub("\\.tex$", ".pdf", tex))
}
