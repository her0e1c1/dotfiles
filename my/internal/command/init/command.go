package initcmd

import (
	_ "embed"
	"fmt"
	"os"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/spf13/cobra"
)

//go:embed init.bash
var bashInit string

func Command() *cobra.Command {
	return &cobra.Command{
		Use:   "init bash",
		Short: "Print Bash functions, completions and a prompt hook",
		Example: `  eval "$(my init bash)"
  bind -x '"\C-t": my open list --insert'
  bind -x '"\C-r": my history command pick --insert --stdin < <(HISTTIMEFORMAT= history)'
  bind -x '"\emu": my url --insert'`,
		Long: "Load the integration in Bash to change directories in the current shell. " +
			"Without it, navigation commands print the selected directory. " +
			"It adds no aliases or key bindings.",
		ValidArgs: []string{"bash"},
		Args:      cobra.MatchAll(cobra.ExactArgs(1), cobra.OnlyValidArgs),
		RunE: func(*cobra.Command, []string) error {
			path, err := os.Executable()
			if err != nil {
				return err
			}
			_, err = fmt.Printf("__my_bin=%s\n%s", shell.Quote(path), bashInit)
			return err
		},
	}
}
