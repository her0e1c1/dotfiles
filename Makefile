.PHONY: install dot pkg macos macos-server env github check fix format-check format-fix shellcheck shellcheck-fix

ENVRC_SOURCE := $(CURDIR)/.envrc.example
ENVRC_TARGET ?= $(HOME)/.envrc
GITHUB_DOTFILES_DIR := $(HOME)/repo/dotfiles
GITHUB_DOTFILES_URL := https://github.com/her0e1c1/dotfiles.git

install: export TARGET := $(TARGET)
install:
	./scripts/install.sh

check: format-check shellcheck

fix: format-fix shellcheck-fix

format-check:
	mise exec -- biome format .

format-fix:
	mise exec -- biome format --write .

shellcheck:
	mise exec -- bash scripts/check-shell.sh

shellcheck-fix:
	mise exec -- bash scripts/check-shell.sh --fix

dot:
	./scripts/install.sh --install-dotfiles

pkg:
	./scripts/install.sh --install-packages

macos:
	./scripts/install.sh --configure-macos

macos-server:
	./scripts/install.sh --configure-macos-server

env:
	@test -f "$(ENVRC_SOURCE)" || { echo "missing: $(ENVRC_SOURCE)"; exit 1; }
	@if [ -e "$(ENVRC_TARGET)" ]; then \
		echo "skipped: $(ENVRC_TARGET) already exists"; \
	else \
		cp "$(ENVRC_SOURCE)" "$(ENVRC_TARGET)"; \
		echo "created: $(ENVRC_TARGET)"; \
	fi

# Reuse the GitHub CLI login for HTTPS operations in the development checkout.
github:
	@if [ -e "$(GITHUB_DOTFILES_DIR)" ] || [ -L "$(GITHUB_DOTFILES_DIR)" ]; then \
		echo "$(GITHUB_DOTFILES_DIR) already exists" >&2; \
		exit 1; \
	fi
	@gh auth status --hostname github.com >/dev/null 2>&1 || \
		gh auth login --hostname github.com --git-protocol https --web
	git clone -c 'credential.https://github.com.helper=' \
		-c 'credential.https://github.com.helper=!gh auth git-credential' \
		"$(GITHUB_DOTFILES_URL)" "$(GITHUB_DOTFILES_DIR)"
