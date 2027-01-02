package worktree

import (
	"cmp"
	"context"
	"fmt"
	"os"
	"os/exec"
	"slices"
	"strings"
	"sync"

	"github.com/her0e1c1/dotfiles/my/internal/list"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/github"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"

	"github.com/spf13/cobra"
)

const (
	worktreeClean       = "clean"
	worktreeUnavailable = "unavailable"
)

type candidate struct {
	git.Worktree

	ignored string
}

type mergedRule func(tree git.Worktree, base string) bool

type operation func(ctx context.Context, trees []git.Worktree, current string) error

func onWorktrees(ctx context.Context, op operation) error {
	current, err := git.Root(ctx)
	if err != nil {
		return err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	return op(ctx, trees, current)
}

func action(name, short string, op operation) *cobra.Command {
	return &cobra.Command{
		Use: name, Short: short, Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error { return onWorktrees(cmd.Context(), op) },
	}
}

func worktreeStatus(ctx context.Context, tree git.Worktree) (string, string) {
	if tree.Unavailable {
		return worktreeUnavailable, ""
	}
	changes, err := process.QuietOutput(ctx, "git", "-c", "core.quotePath=false", "-C", tree.Path,
		"status", "--porcelain", "--untracked-files=normal", "--ignored", "--ignore-submodules=none")
	if err != nil {
		return worktreeUnavailable, ""
	}
	if tree.Locked {
		return "locked", ""
	}
	var paths []string
	for line := range strings.Lines(changes) {
		path, found := strings.CutPrefix(strings.TrimSuffix(line, "\n"), "!! ")
		if !found {
			return "dirty", ""
		}
		paths = append(paths, path)
	}
	return worktreeClean, strings.Join(paths, ", ")
}

func mergedIntoBaseOrPullRequest(ctx context.Context) mergedRule {
	pullRequests := sync.OnceValue(func() []github.PullRequest {
		prs, err := github.Checkout().PullRequests(ctx, "merged", "headRefName,headRefOid", github.PullRequestLimit)
		if err != nil {
			process.Report(fmt.Errorf(
				"my worktree clean: cannot read merged pull requests, checking only the main worktree HEAD: %w", err))
		}
		return prs
	})
	return func(tree git.Worktree, base string) bool {
		return exec.CommandContext(ctx, "git", "merge-base", "--is-ancestor", tree.Head, base).Run() == nil ||
			slices.ContainsFunc(pullRequests(), func(pr github.PullRequest) bool {
				return pr.Head == tree.Branch && pr.HeadOID == tree.Head
			})
	}
}

type table struct {
	header []string
	rows   [][]string
}

func (t table) Header() []string { return t.header }
func (t table) Rows() [][]string { return t.rows }

func worktreeHeader() []string { return []string{list.Mark(false, "BRANCH"), "STATUS", "PATH"} }

func worktreeRow(tree git.Worktree, current, status string) []string {
	return []string{list.Mark(tree.Path == current, cmp.Or(tree.Branch, "(detached)")), status, tree.Path}
}

func removable(ctx context.Context, tree git.Worktree, status string, trees []git.Worktree, current string) bool {
	return tree.Branch != "" && status == worktreeClean && git.Removable(ctx, tree, trees, current)
}

type destination struct {
	name, path string
}

func localBranches(ctx context.Context, picking bool) ([]string, map[string][]string, error) {
	details := make(map[string][]string)
	if picking {
		names, err := git.OtherLocalBranches(ctx)
		for _, name := range names {
			details[name] = nil
		}
		return names, details, err
	}
	const fieldCount = 5
	const format = "%(refname:lstrip=2)%09%(committerdate:short)%09%(upstream:short)%09" +
		"%(upstream:track)%09%(objectname:short) %(subject)"
	refs, err := process.Output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
	if err != nil {
		return nil, nil, err
	}
	var names []string
	for line := range strings.Lines(refs) {
		fields := strings.SplitN(strings.TrimSuffix(line, "\n"), "\t", fieldCount)
		names = append(names, fields[0])
		details[fields[0]] = []string{fields[1], strings.TrimSpace(fields[2] + " " + fields[3]), fields[4]}
	}
	return names, details, nil
}

func detachedDetails(ctx context.Context, head string) []string {
	commit, err := process.QuietOutput(ctx, "git", "log", "-1", "--format=%cs%x09%h %s", head)
	if err != nil {
		return nil
	}
	date, subject, _ := strings.Cut(commit, "\t")
	return []string{date, "", subject}
}

func worktreeRows(
	ctx context.Context, trees []git.Worktree, current string, picking bool, details map[string][]string,
) ([][]string, error) {
	return git.ReadInOrder(ctx, trees, func(tree git.Worktree) ([]string, error) {
		status, _ := worktreeStatus(ctx, tree)
		if picking && (tree.Path == current || status == worktreeUnavailable) {
			return nil, nil
		}
		info := details[tree.Branch]
		if !picking && tree.Branch == "" {
			info = detachedDetails(ctx, tree.Head)
		}
		return append(worktreeRow(tree, current, status), info...), nil
	})
}

func destinations(
	ctx context.Context, trees []git.Worktree, current string, picking bool,
) (table, []destination, error) {
	shown := table{header: worktreeHeader(), rows: nil}
	if !picking {
		shown.header = append(shown.header, "DATE", "UPSTREAM", "COMMIT")
	}
	names, details, err := localBranches(ctx, picking)
	if err != nil {
		return shown, nil, err
	}
	rows, err := worktreeRows(ctx, trees, current, picking, details)
	if err != nil {
		return shown, nil, err
	}
	var choices []destination
	for i, tree := range trees {
		delete(details, tree.Branch)
		if rows[i] == nil {
			continue
		}
		shown.rows = append(shown.rows, rows[i])
		choices = append(choices, destination{name: tree.Branch, path: tree.Path})
	}
	for _, name := range names {
		info, ok := details[name]
		if !ok {
			continue
		}
		row := []string{list.Mark(false, name), "branch", ""}
		row = append(row, info...)
		shown.rows = append(shown.rows, row)
		choices = append(choices, destination{name: name, path: ""})
	}
	return shown, choices, nil
}

func listWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	shown, _, err := destinations(ctx, trees, current, false)
	if err != nil {
		return err
	}
	return list.Write(os.Stdout, shown)
}

func (c commands) enterOtherWorktree(ctx context.Context, trees []git.Worktree, current string) error {
	shown, choices, err := destinations(ctx, trees, current, true)
	if err != nil {
		return err
	}
	if len(choices) == 0 {
		_, err = fmt.Fprintln(os.Stderr, "No eligible worktrees.")
		return err
	}
	header, rows := list.Format(shown)
	for i, choice := range choices {
		rows[i] = cmp.Or(choice.path, choice.name) + "\t" + rows[i]
	}
	menu := picker.History("worktree go", "go", nil)
	menu.Preview = picker.WithID("case " + picker.ID + " in\n/*) " + picker.WorktreeSummary(picker.ID) +
		" ;;\n*) " + picker.BranchLog(picker.ID) + " ;;\nesac")
	menu.Copy, menu.Caption = "path or branch", header
	result, err := c.pick.Choose(ctx, rows, menu)
	if err != nil {
		return err
	}
	choice := choices[result.Indices[0]]
	if result.Key == picker.CopyKey {
		return desktop.Copy(ctx, strings.NewReader(cmp.Or(choice.path, choice.name)))
	}
	if choice.path == "" {
		return EnterBranch(ctx, c.sh, choice.name)
	}
	return c.sh.ChangeDirectory(ctx, choice.path)
}

func removeNamedWorktree(name string) operation {
	return func(ctx context.Context, trees []git.Worktree, current string) error {
		for _, tree := range trees {
			if tree.Branch == "" || tree.Branch != name {
				continue
			}
			status, ignored := worktreeStatus(ctx, tree)
			if !removable(ctx, tree, status, trees, current) {
				return fmt.Errorf("my worktree rm: cannot remove protected or changed worktree %q", name)
			}
			return removeWorktrees(ctx, []candidate{{Worktree: tree, ignored: ignored}}, current, nil)
		}
		return fmt.Errorf("my worktree rm: no worktree for branch %q", name)
	}
}

func (c commands) removePickedWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	choices, header, rows, err := eligibleWorktrees(ctx, trees, current, func(tree git.Worktree, status string) bool {
		return removable(ctx, tree, status, trees, current)
	})
	if err != nil || len(rows) == 0 {
		return err
	}
	menu := picker.History("worktree rm", "prompt for confirmation", nil)
	menu.Caption = header
	indices, err := c.pick.Indices(ctx, rows, menu)
	if err != nil {
		return err
	}
	selected := make([]candidate, len(indices))
	for i, index := range indices {
		selected[i] = choices[index]
	}
	return removeWorktrees(ctx, selected, current, nil)
}

func cleanWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	merged := mergedIntoBaseOrPullRequest(ctx)
	selected, _, _, err := eligibleWorktrees(ctx, trees, current, func(tree git.Worktree, status string) bool {
		return removable(ctx, tree, status, trees, current) && merged(tree, trees[0].Head)
	})
	if err != nil || len(selected) == 0 {
		return err
	}
	return removeWorktrees(ctx, selected, current, merged)
}

func eligibleWorktrees(
	ctx context.Context, trees []git.Worktree, current string, eligible func(tree git.Worktree, status string) bool,
) ([]candidate, string, []string, error) {
	var choices []candidate
	shown := table{header: worktreeHeader(), rows: nil}
	for _, tree := range trees {
		status, ignored := worktreeStatus(ctx, tree)
		if tree.Path != current && status != worktreeUnavailable && eligible(tree, status) {
			choices = append(choices, candidate{Worktree: tree, ignored: ignored})
			shown.rows = append(shown.rows, worktreeRow(tree, current, status))
		}
	}
	if len(choices) == 0 {
		_, err := fmt.Fprintln(os.Stderr, "No eligible worktrees.")
		return nil, "", nil, err
	}
	header, rows := list.Format(&shown)
	return choices, header, rows, nil
}

func purgeWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	var targets []git.Worktree
	for _, tree := range trees[1:] {
		if purgeable(ctx, tree, trees, current) {
			targets = append(targets, tree)
		}
	}
	if len(targets) == 0 {
		_, err := fmt.Println("No secondary worktrees to purge.")
		return err
	}
	ok, err := confirmPurge(targets)
	if err != nil || !ok {
		return err
	}
	return process.Each(ctx, targets, func(tree git.Worktree) error {
		return git.RemoveWorktree(ctx, tree, current, true)
	})
}

func confirmPurge(targets []git.Worktree) (bool, error) {
	if _, err := fmt.Println("Secondary worktrees to purge:"); err != nil {
		return false, err
	}
	for _, tree := range targets {
		if _, err := fmt.Printf("- %q\n", tree.Path); err != nil {
			return false, err
		}
	}
	return process.Confirm(
		"Local changes, untracked files and ignored files will be lost.\nPurge these worktrees? [y/N] ")
}

func purgeable(ctx context.Context, tree git.Worktree, trees []git.Worktree, current string) bool {
	if !git.Removable(ctx, tree, trees, current) {
		return false
	}
	status, _ := worktreeStatus(ctx, tree)
	return status != worktreeUnavailable
}

func removeWorktrees(ctx context.Context, selected []candidate, current string, merged mergedRule) error {
	shown := table{header: worktreeHeader(), rows: nil}
	for _, tree := range selected {
		shown.rows = append(shown.rows, worktreeRow(tree.Worktree, current, worktreeClean))
	}
	header, rows := list.Format(&shown)
	var prompt strings.Builder
	prompt.WriteString(header + "\n")
	for i, tree := range selected {
		prompt.WriteString(rows[i] + "\n")
		if tree.ignored != "" {
			prompt.WriteString("    Ignored files that will be deleted: " + tree.ignored + "\n")
		}
	}
	ok, err := process.Confirm(prompt.String() + "Remove these worktrees and keep branches? [y/N] ")
	if err != nil || !ok {
		return err
	}
	return process.Each(ctx, selected, func(tree candidate) error {
		return remove(ctx, tree, current, merged)
	})
}

func remove(ctx context.Context, tree candidate, current string, merged mergedRule) error {
	if merged != nil && !merged(tree.Worktree, "main-worktree/HEAD") {
		return fmt.Errorf("my worktree: %s is no longer merged", tree.Branch)
	}
	status, ignored := worktreeStatus(ctx, tree.Worktree)
	if status != worktreeClean || ignored != tree.ignored {
		return fmt.Errorf("my worktree: worktree changed, refusing to remove %q", tree.Path)
	}
	return git.RemoveWorktree(ctx, tree.Worktree, current, false)
}
