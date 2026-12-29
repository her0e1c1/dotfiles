package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"runtime"
	"slices"
	"strings"
	"sync"

	"github.com/spf13/cobra"
)

func urlCommand() *cobra.Command {
	var printOnly bool
	cmd := &cobra.Command{
		Use:   "url [--print] [--] [query ...]",
		Short: "Find URLs in tmux, files and Git history" + multiSelectHelp,
		Long: `Search HTTP and HTTPS links in fzf. Inside tmux, search all panes on the
current server, starting with this pane. Inside a Git worktree, include
non-ignored text files (including untracked files) and commit messages
across all local refs. Each URL appears once, with its first source.

Use Tab to select multiple URLs. Ctrl-P toggles the preview. Enter opens
the selection in the browser or prints it with --print. Ctrl-Y copies the
URLs, one per line. In Bash, Alt-m u inserts them into the command line.`,
		Example: "  my url\n  my url localhost\n  my url --print docs",
		RunE: func(cmd *cobra.Command, words []string) error {
			entries, err := searchURLs(cmd.Context())
			if len(entries) == 0 {
				if err != nil {
					return err
				}
				return errors.New("my url: no HTTP or HTTPS URLs found in tmux or the current repository")
			}
			if err != nil {
				cmd.PrintErrln("my url:", err)
			}
			return pickURLs(cmd.Context(), entries, words, printOnly)
		},
	}
	cmd.Flags().BoolVar(&printOnly, "print", false, "Print the selection on Enter, one URL per line")
	return cmd
}

func searchURLs(ctx context.Context) ([]urlEntry, error) {
	var panes []urlEntry
	var paneErr error
	var wg sync.WaitGroup
	if os.Getenv("TMUX") != "" {
		wg.Go(func() { panes, paneErr = tmuxURLs(ctx) })
	}
	repo, repoErr := repositoryURLs(ctx)
	wg.Wait()
	return slices.Concat(panes, repo), errors.Join(paneErr, repoErr)
}

func urlRows(entries []urlEntry) ([]string, map[string]bool) {
	var rows []string
	seen := make(map[string]bool)
	for _, entry := range entries {
		if seen[entry.address] {
			continue
		}
		seen[entry.address] = true
		source := strings.ReplaceAll(urlText(entry.source), "\n", " ")
		const previewLimit = 4096
		preview := urlText(entry.preview[:min(len(entry.preview), previewLimit)])
		rows = append(rows, source+"\t"+entry.address+"\t"+preview)
	}
	return rows, seen
}

func pickURLs(ctx context.Context, entries []urlEntry, words []string, printOnly bool) error {
	rows, seen := urlRows(entries)
	action := "Enter: open"
	if printOnly {
		action = "Enter: print"
	}
	result, err := fzfOutput(ctx, rows, "\x00", "--scheme=history", "--read0", "--print0", "--multi",
		"--prompt", "URL > ", "--query", strings.Join(words, " "), "--delimiter", `\t`,
		"--with-nth=1,2", "--accept-nth=2", "--expect", copyKey,
		"--header", multiSelectHeader+"   "+action+"   Ctrl-Y: copy   Ctrl-P: preview",
		"--with-shell", "sh -c", "--preview", `printf '%s\n' {3}`, "--preview-window", "down,40%,wrap",
		"--bind", "ctrl-p:toggle-preview")
	if fzfCanceled(err) {
		return nil
	}
	if err != nil {
		return err
	}
	if len(result) <= 1 || (result[0] != "" && result[0] != copyKey) {
		return errSelection
	}
	for _, address := range result[1:] {
		if !seen[address] {
			return errSelection
		}
		delete(seen, address)
	}
	return useURLs(ctx, result[1:], result[0] == copyKey, printOnly)
}

func useURLs(ctx context.Context, addresses []string, copyOnly, printOnly bool) error {
	if copyOnly {
		return copyToClipboard(ctx, strings.NewReader(strings.Join(addresses, "\n")))
	}
	if printOnly {
		_, err := fmt.Println(strings.Join(addresses, "\n"))
		return err
	}
	for _, address := range addresses {
		if err := openURL(ctx, address); err != nil {
			return err
		}
	}
	return nil
}

func openURL(ctx context.Context, address string) error {
	opener := "xdg-open"
	if hasCommand("wslview") {
		opener = "wslview"
	} else if runtime.GOOS == "darwin" {
		opener = "open"
	}
	return run(ctx, opener, address)
}
