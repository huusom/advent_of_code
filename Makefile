# Default to current year and day if not provided
YEAR ?= $(shell date +%Y)
DAY ?= $(shell date +%d | xargs printf "%02d")

.PHONY: all get user
all: get

get:
	@echo "Running aocli for year $(YEAR), day $(DAY)"
	@./aocli -y $(YEAR) --day $(DAY) get
	@mv input.txt "./$(YEAR)/inputs/$(DAY).txt"

user:
	@./aocli user