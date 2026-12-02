.PHONY: install dot pkg macos macos-server env github skill skills check fix format-check format-fix shellcheck shellcheck-fix

install: export TARGET := $(TARGET)
install:
	./scripts/install.sh

check: format-check shellcheck

fix: format-fix shellcheck-fix

format-check:
	mise exec -- ./scripts/format.sh

format-fix:
	mise exec -- ./scripts/format.sh --write

shellcheck:
	mise exec -- ./scripts/check-shell.sh

shellcheck-fix:
	mise exec -- ./scripts/check-shell.sh --fix

dot:
	./scripts/install.sh --install-dotfiles

pkg:
	./scripts/install.sh --install-packages

macos:
	./scripts/install.sh --configure-macos

macos-server:
	./scripts/macos-server.sh

env:
	@./scripts/env.sh

github:
	@./scripts/github.sh

skill: skills

skills:
	@bash ./scripts/skills.sh
