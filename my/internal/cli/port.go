package cli

import (
	"fmt"

	"github.com/her0e1c1/dotfiles/my/internal/core/tcp"
	"github.com/spf13/cobra"
)

func ValidPorts(_ *cobra.Command, args []string) error {
	for _, number := range args {
		if _, valid := tcp.ParsePort(number); !valid {
			return fmt.Errorf("invalid TCP port %q", number)
		}
	}
	return nil
}
