module github.com/her0e1c1/dotfiles/my

go 1.26.0

require (
	github.com/BurntSushi/toml v1.6.0
	github.com/bmatcuk/doublestar/v4 v4.10.7 // Match ** against paths after ripgrep has excluded ignored files.
	github.com/creack/pty v1.1.24
	github.com/google/go-cmp v0.7.0
	github.com/mattn/go-runewidth v0.0.34 // Align list columns that hold emoji and CJK text.
	github.com/rogpeppe/go-internal v1.16.0
	github.com/samber/lo v1.53.0
	github.com/spf13/cobra v1.10.2 // Parse commands and flags, print the help and complete words on Tab.
	golang.org/x/sync v0.25.0
	golang.org/x/sys v0.51.0 // Lock path histories and probe TCP ports without listening.
	golang.org/x/term v0.49.0 // Detect terminals for highlighting and replacement prompts.
	golang.org/x/text v0.45.0 // Full Unicode case folding for history searches.
	mvdan.cc/sh/v3 v3.15.0
)

require (
	github.com/clipperhouse/uax29/v2 v2.2.0 // indirect
	github.com/inconshreveable/mousetrap v1.1.0 // indirect
	github.com/spf13/pflag v1.1.0 // indirect
)
