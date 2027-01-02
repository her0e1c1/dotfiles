package watch

import (
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/spf13/cobra"
	"golang.org/x/term"
)

const clearScreen = "\033[H\033[2J"

func Command(pick fzf.Picker, sh shell.Shell) *cobra.Command {
	var here, once bool
	var seconds string
	cmd := &cobra.Command{
		Use:   "watch [worktree | --here | -- COMMAND [ARG ...]]",
		Short: "Monitor Git worktrees, this checkout's services or an external command",
		Long: `Refresh after each run. Use --once for a single snapshot.
Worktree lists changed and untracked file counts, tracked lines vs HEAD,
latest changed file time and tmux status. --here shows Git, local listeners,
Compose containers, registered Traefik routes and tmux for this checkout.
In a terminal use arrows to select, Tab for the next section, Enter to act,
r to refresh and q to leave. A star marks the current checkout and ! a change.
In worktree, Enter changes directory, d shows the diff, t opens tmux and
o opens the directory. With --here, Enter runs the selected resource action.
After --, run the executable directly and repeat even after a nonzero exit.`,
		Example:   "  my watch worktree\n  my watch --here\n  my watch --interval 0.5 -- docker ps",
		ValidArgs: []string{"worktree"},
		Args: func(cmd *cobra.Command, args []string) error {
			return validate(cmd.ArgsLenAtDash(), args, here)
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			interval, err := time.ParseDuration(seconds + "s")
			if err != nil || interval <= 0 {
				return errors.New("interval must be positive seconds")
			}
			if cmd.ArgsLenAtDash() == 0 {
				return repeat(cmd.Context(), args, interval, once)
			}
			return monitor(cmd.Context(), pick, sh, here, interval, once)
		},
	}
	cmd.Flags().BoolVar(&here, "here", false, "Show resources for the current worktree")
	cmd.Flags().BoolVar(&once, "once", false, "Print once and exit")
	cmd.Flags().StringVarP(&seconds, "interval", "n", "1", "Seconds between updates")
	return cmd
}

func repeat(ctx context.Context, args []string, interval time.Duration, once bool) error {
	redraw := !once && term.IsTerminal(int(os.Stdout.Fd()))
	for {
		if redraw {
			if _, err := fmt.Print(clearScreen); err != nil {
				return err
			}
		}
		err := process.Run(ctx, args[0], args[1:]...)
		if once || !retry(err) {
			return err
		}
		select {
		case <-ctx.Done():
			return ctx.Err()
		case <-time.After(interval):
		}
	}
}

func validate(dash int, args []string, here bool) error {
	if dash == 0 && len(args) > 0 && !here {
		return nil
	}
	if dash < 0 && ((here && len(args) == 0) || (!here && len(args) == 1 && args[0] == "worktree")) {
		return nil
	}
	return errors.New("choose worktree, --here or -- COMMAND")
}

func retry(err error) bool {
	exit, ok := errors.AsType[*exec.ExitError](err)
	return err == nil || ok && exit.ExitCode() >= 0
}
