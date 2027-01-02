package cli_test

import (
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/app"
	"github.com/spf13/cobra"
)

func TestFlagShorthandsKeepOneMeaning(t *testing.T) {
	longNames := map[string]string{}
	var visit func(cmd *cobra.Command)
	visit = func(cmd *cobra.Command) {
		if all := cmd.Flags().Lookup("all"); all != nil && all.Shorthand != "" {
			t.Errorf("%s: --all has -%s", cmd.CommandPath(), all.Shorthand)
		}
		for letter := 'A'; letter <= 'z'; letter++ {
			flag := cmd.Flags().ShorthandLookup(string(letter))
			if flag == nil {
				continue
			}
			if name, seen := longNames[flag.Shorthand]; seen && name != flag.Name {
				t.Errorf("%s: -%s means --%s, elsewhere --%s", cmd.CommandPath(), flag.Shorthand, flag.Name, name)
			}
			longNames[flag.Shorthand] = flag.Name
		}
		for _, child := range cmd.Commands() {
			visit(child)
		}
	}
	visit(app.Command(shell.New(nil)))
}
