.PHONY: analysis study1 study2 si congress test

analysis: study1 study2 si congress

study1:
	Rscript scripts/01_results_w1.R

study2:
	Rscript scripts/02_results_w2.R

si: study1 study2
	Rscript scripts/03_si.R

congress: study1 study2
	Rscript scripts/04_congress.R

test: analysis
	Rscript -e 'testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'
