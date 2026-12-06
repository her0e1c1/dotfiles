.DEFAULT_GOAL := bash

HERE := $(patsubst %/,%,$(dir $(abspath $(lastword $(MAKEFILE_LIST)))))
SUBDIR := $(patsubst /%,%,$(patsubst $(HERE)%,%,$(CURDIR)))
WORKDIR := /workspace/$(SUBDIR)
script_dir = $(patsubst %/,%,$(dir $(1)))

SCRIPT_TARGETS := $(shell find . -type f -name '*.sh')
# Only scripts/sql runs against the database, so dumps such as table.sql never become targets.
SQL_TARGETS := $(patsubst $(CURDIR)/%,%,$(shell find $(HERE)/scripts/sql -type f -name '*.sql'))

.PHONY: setup
setup: $(HERE)/.env build
	@echo "Edit $(HERE)/.env before connecting to Google Cloud."

.env: $(HERE)/.env

$(HERE)/.env:
	umask 077 && cp "$(HERE)/.env.example" "$@"

.PHONY: ready
ready:
	@test -f "$(HERE)/.env" && docker image inspect dev-gcp:latest >/dev/null || { \
		echo "Run 'make setup' in $(HERE) to create .env and build dev-gcp:latest." >&2; \
		exit 1; \
	}

.PHONY: $(SCRIPT_TARGETS)
$(SCRIPT_TARGETS):
	@docker compose run --rm -q \
		-w $(WORKDIR) \
		--entrypoint direnv \
		dev \
		exec $(call script_dir,$@) bash $@ $(ARGS)

.PHONY: $(SQL_TARGETS)
$(SQL_TARGETS):
	@docker compose --profile sql up -d --wait proxy-sql
	docker compose run --rm -q -T -i \
		-w /workspace \
		--entrypoint /bin/sh \
		dev \
		-c '/workspace/scripts/mysql.sh' < "$@"

.PHONY: dev
dev:
	devcontainer exec --workspace-folder "$(HERE)" /bin/bash

.PHONY: build
build:
	devcontainer build --workspace-folder "$(HERE)" --config "$(HERE)/.devcontainer.build.json" --image-name dev-gcp:latest

.PHONY: up
up: ready
	devcontainer up --workspace-folder "$(HERE)"

.PHONY: bash
bash: ready
	docker compose run -w $(WORKDIR) --rm -q dev /bin/bash --login

.PHONY: down
down:
	docker compose --profile '*' down

.PHONY: clean
clean:
	docker compose --profile '*' down -v --remove-orphans

.PHONY: pull
pull:
	docker compose pull

# login and auth sign in against the host's ~/.config/gcloud, so gcloud adds the account
# next to the ones already there and keeps the existing config. The host gcloud can use
# the result, and copy then syncs it into the volume the containers use.
.PHONY: login
login:
	docker compose run --rm -q -e CLOUDSDK_CONFIG=/host/gcloud gcloud gcloud auth login --no-launch-browser
	$(MAKE) -C "$(HERE)" copy

.PHONY: copy
copy:
	docker compose run --rm -q --entrypoint /bin/sh gcloud -c 'mkdir -p /config/gcloud && cp -a /host/gcloud/. /config/gcloud/'

.PHONY: auth
auth:
	docker compose run --rm -q -e CLOUDSDK_CONFIG=/host/gcloud gcloud gcloud auth application-default login --no-launch-browser
	$(MAKE) -C "$(HERE)" copy

.PHONY: gke
gke: scripts/gke/init.sh

.PHONY: proxy-sql
proxy-sql:
	docker compose --profile sql down proxy-sql
	docker compose --profile sql up -d proxy-sql

.PHONY: proxy-gke
proxy-gke:
	docker compose --profile gke down proxy-gke
	docker compose --profile gke up -d proxy-gke

.PHONY: adminer
adminer:
	docker compose --profile adminer --profile sql down adminer
	docker compose --profile adminer --profile sql up -d --wait proxy-sql adminer
	@echo "Adminer: http://$$(docker compose --profile adminer --profile sql port adminer 8080)/"

.PHONY: mysql
mysql:
	docker compose --profile sql up -d --wait proxy-sql
	docker compose run --rm -q --entrypoint /workspace/scripts/mysql.sh dev

.PHONY: mysql-table
mysql-table:
	docker compose --profile sql up -d --wait proxy-sql
	docker compose run --rm -q -w /workspace --entrypoint /bin/sh dev \
		-c 'mysqldump --protocol=TCP -h "$$MYSQL_HOST" -P "$$MYSQL_PORT" -u "$$MYSQL_USER" --no-data --result-file=/workspace/table.sql "$${MYSQL_DATABASE:?MYSQL_DATABASE is required}"'

.PHONY: schemaspy
schemaspy:
	docker compose --profile sql up -d --wait proxy-sql
	docker compose --profile sql --profile schemaspy run --rm schemaspy

.PHONY: mysqlsh
mysqlsh:
	docker compose --profile sql up -d --wait proxy-sql
	docker compose run --rm -q mysql sh scripts/mysql/check-for-server-upgrade.sh $(ARGS)

.PHONY: k9s
k9s:
	docker compose --profile k9s --profile gke run --rm -q k9s
