.DEFAULT_GOAL := bash

TESTS := $(shell find tests -type f -name '*.spec.ts') $(wildcard generated.spec.ts)
# Keep these in sync with package.json so Make works without Node on the host.
NPM_SCRIPTS := init init-agents init-skills test headed codegen

.PHONY: $(TESTS)
$(TESTS):
	docker compose run --rm dev npx playwright test "$@"

.PHONY: $(NPM_SCRIPTS)
$(NPM_SCRIPTS):
	docker compose run --rm dev npm run $(subst -,:,$@)

.PHONY: test-ui
test-ui:
	docker compose run --rm -p 127.0.0.1:9323:9323 dev npm run test:ui

.PHONY: install ci
install ci:
	docker compose run --rm dev npm $@

.PHONY: setup
setup: ci

.PHONY: dev
dev:
	devcontainer exec --workspace-folder "$(CURDIR)" /bin/bash

.PHONY: up
up:
	devcontainer up --workspace-folder "$(CURDIR)"

.PHONY: bash
bash:
	docker compose run --rm dev /bin/bash

.PHONY: down
down:
	docker compose down

.PHONY: clean
clean:
	docker compose down -v --remove-orphans
