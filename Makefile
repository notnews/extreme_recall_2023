.PHONY: analysis scores study1 study2 si congress media test

analysis: scores study1 study2 si congress media

scores:
	Rscript scripts/00_politician_scores.R

study1: scores
	Rscript scripts/01_results_w1.R

study2: scores
	Rscript scripts/02_results_w2.R

si: study1 study2
	Rscript scripts/03_si.R

congress: study1 study2
	Rscript scripts/04_congress.R

media: study1
	Rscript scripts/05_media.R

test: analysis
	Rscript -e 'testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'
