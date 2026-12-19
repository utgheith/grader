# The grader's checks (./setup makes .venv/ and makerfs first)
PYTHON := src test template
MAKERS := $(shell find template test -name maker.py | sed 's/[^A-Za-z0-9_./-]/\\&/g')

.PHONY: test cluster lint format
test: ## the end-to-end tests, on made-up students
	test/run.sh
cluster: ## schedulers, runners and the database, killed at random (IMAGE: one with make)
	PYTHONPATH=$(CURDIR)/src .venv/bin/python test/cluster.py $(or $(IMAGE),$(error make cluster IMAGE=...))
lint: ## ruff's checks and format, and the types (mypy); and that the scripts parse
	ruff check $(PYTHON)
	ruff format --check $(PYTHON)
	cd src && MYPYPATH=../template/lib mypy --strict --python-executable ../.venv/bin/python *.py
	cd test && MYPYPATH=../src mypy --strict --python-executable ../.venv/bin/python *.py
	@# (one at a time: each is a maker of its own)
	for f in $(MAKERS); do MYPYPATH=template/lib mypy --strict --python-executable .venv/bin/python "$$f" || exit 1; done
	for f in setup bump setup-db-server setup-db-client test/run.sh; do bash -n $$f || exit 1; done
	for f in grader run; do sh -n $$f || exit 1; done
format: ## ruff format, and imports sorted
	ruff check --fix --select I $(PYTHON)
	ruff format $(PYTHON)
