ERL       ?= erl
ERLC      ?= $(ERL)c

# Prefer an installed Rebar; download a local copy only as a fallback.
REBAR := $(shell command -v rebar3 2>/dev/null || echo ./rebar3)
REBAR_URL := https://s3.amazonaws.com/rebar3/rebar3
REBAR_OPTS ?=

# Default target - update sources and call all compile rules in succession
.PHONY: all

all: compile

./rebar3:
	$(ERL) -noshell -s inets -s ssl \
	  -eval '{ok, saved_to_file} = httpc:request(get, {"$(REBAR_URL)", []}, [{ssl, [ {verify, verify_none} ]}], [{stream, "$@"}])' \
	  -s init stop
	chmod +x $@

# Use Rebar to get, update and compile dependencies
.PHONY: upgrade-deps compile compile shell dialyzer xref test edoc

upgrade-deps: $(REBAR)
	$(REBAR) $(REBAR_OPTS) upgrade

compile: $(REBAR)
	$(REBAR) $(REBAR_OPTS) compile

shell: $(REBAR) compile
	$(REBAR) $(REBAR_OPTS) shell

dialyzer: $(REBAR)
	$(REBAR) dialyzer

xref: $(REBAR)
	$(REBAR) as test xref

test: $(REBAR)
	$(REBAR) as test ct
	$(REBAR) as test eunit

edoc: $(REBAR)
	$(REBAR) ex_doc

# Cleaning
.PHONY: clean_logs
clean_logs:
	@echo "deleting logs:"
	rm -f erl_crash.dump
	rm -rf priv/log/*

.PHONY: clean
clean: clean_logs $(REBAR)
	@echo "removing:"
	@echo "cleaning ebin:"
	$(REBAR) $(REBAR_OPTS) clean

.PHONY: dist-clean
dist-clean: clean
	$(REBAR) $(REBAR_OPTS) clean -a
	rm -f ./rebar3
