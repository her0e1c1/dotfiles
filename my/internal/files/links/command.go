package links

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"
	"sync"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func Command(pick picker.Picker, sh shell.Shell) *cobra.Command {
	var printOnly, insert bool
	cmd := &cobra.Command{
		Use:   "url [--print] [--] [query ...]",
		Short: "Find URLs in tmux, files and Git history" + picker.MultiSelectHelp,
		Long: `Search HTTP and HTTPS links in fzf. Inside tmux, search all panes on the
current server, starting with this pane. Inside a Git worktree, include
non-ignored text files (including untracked files) and commit messages
across all local refs. Each URL appears once, with its first source.

Use Tab to select multiple URLs. Ctrl-P toggles the preview. Enter opens
the selection in the browser or prints it with --print. Ctrl-Y copies the
URLs, one per line. Use my url --insert in a Bash binding to insert them.`,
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
			return pickURLs(cmd.Context(), pick, sh, entries, words, printOnly, insert)
		},
	}
	cmd.Flags().BoolVar(&printOnly, "print", false, "Print the selection on Enter, one URL per line")
	shell.WithReadline(sh, cmd, &insert)
	cmd.MarkFlagsMutuallyExclusive("print", "insert")
	return cmd
}

func searchURLs(ctx context.Context) ([]entry, error) {
	var panes []entry
	var paneErr error
	var wg sync.WaitGroup
	wg.Go(func() {
		screens, err := tmux.Screens(ctx)
		for _, screen := range screens {
			panes = append(panes, paneURLs(screen.Label, screen.Text)...)
		}
		paneErr = err
	})
	repo, repoErr := repositoryURLs(ctx)
	wg.Wait()
	return slices.Concat(panes, repo), errors.Join(paneErr, repoErr)
}

func rowsForURLs(entries []entry) ([]string, []string) {
	var rows, addresses []string
	seen := make(map[string]bool)
	for _, entry := range entries {
		if seen[entry.address] {
			continue
		}
		seen[entry.address] = true
		addresses = append(addresses, entry.address)
		source := strings.ReplaceAll(cleanText(entry.source), "\n", " ")
		const previewLimit = 4096
		preview := cleanText(entry.preview[:min(len(entry.preview), previewLimit)])
		rows = append(rows, source+"\t"+entry.address+"\t"+preview)
	}
	return rows, addresses
}

func urlMenu(words []string, printOnly, insert bool) *picker.Menu {
	action := "Enter: open"
	menu := picker.History("URL", words)
	if insert {
		action = "Enter: insert"
		menu.Query = ""
	} else if printOnly {
		action = "Enter: print"
	}
	menu.Multi = true
	menu.Keys = []string{picker.CopyKey}
	menu.Header = picker.MultiSelectHeader + "   " + action + "   Ctrl-Y: copy   Ctrl-P: preview"
	menu.Preview = picker.LabeledDetails()
	return menu
}

func pickURLs(
	ctx context.Context, pick picker.Picker, sh shell.Shell,
	entries []entry, words []string, printOnly, insert bool,
) error {
	rows, addresses := rowsForURLs(entries)
	choice, err := pick.Choose(ctx, rows, urlMenu(words, printOnly, insert))
	if err != nil {
		return err
	}
	result := make([]string, len(choice.Indices))
	for i, index := range choice.Indices {
		if index < 0 || index >= len(addresses) || addresses[index] == "" {
			return picker.ErrSelection
		}
		result[i], addresses[index] = addresses[index], ""
	}
	if choice.Key == picker.CopyKey {
		return desktop.Copy(ctx, strings.NewReader(strings.Join(result, "\n")))
	}
	if insert {
		return sh.SetReadline(shell.AppendWords(words[0], result, shell.Quote), words[1])
	}
	return useURLs(ctx, result, printOnly)
}

func useURLs(ctx context.Context, addresses []string, printOnly bool) error {
	if printOnly {
		_, err := fmt.Println(strings.Join(addresses, "\n"))
		return err
	}
	for _, address := range addresses {
		if err := desktop.OpenURL(ctx, address); err != nil {
			return err
		}
	}
	return nil
}
