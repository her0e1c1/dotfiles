package branch

import (
	"context"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
)

func Switch(ctx context.Context, sh shell.Shell, name string) error {
	row, err := process.Output(ctx, "git", "for-each-ref",
		"--format=%(HEAD)%(refname:lstrip=2)%09%(worktreepath)", "refs/heads/"+name)
	if err != nil {
		return err
	}
	branch, path, _ := strings.Cut(row, "\t")
	if branch == "*"+name {
		return nil
	}
	if branch != " "+name {
		return fmt.Errorf("no local branch named %q", name)
	}
	if path != "" {
		return sh.ChangeDirectory(ctx, path)
	}
	return process.Run(ctx, "git", "switch", "--no-guess", "--", name)
}
