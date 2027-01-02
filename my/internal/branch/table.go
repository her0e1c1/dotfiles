package branch

import (
	"context"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/list"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type table [][]string

func (table) Header() []string {
	return []string{list.Mark(false, "BRANCH"), "DATE", "UPSTREAM", "WORKTREE"}
}

func (t table) Rows() [][]string {
	return t
}

func readTable(ctx context.Context) (table, error) {
	const format = "%(HEAD)%09%(refname:lstrip=2)%09%(committerdate:short)%09" +
		"%(upstream:short)%09%(upstream:track)%09%(worktreepath)"
	const fieldCount = 6
	refs, err := process.Output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
	if err != nil || refs == "" {
		return nil, err
	}
	var rows table
	for line := range strings.SplitSeq(refs, "\n") {
		fields := strings.SplitN(line, "\t", fieldCount)
		upstream := strings.TrimSpace(fields[3] + " " + fields[4])
		rows = append(rows, []string{list.Mark(fields[0] == "*", fields[1]), fields[2], upstream, fields[5]})
	}
	return rows, nil
}
