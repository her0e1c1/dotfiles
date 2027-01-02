package tcp

import (
	"context"
	"fmt"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/spf13/cobra"
)

func ParsePort(number string) (int, bool) {
	n, err := strconv.ParseUint(number, 10, 16)
	return int(n), err == nil && number[0] != '0'
}

func ValidPorts(_ *cobra.Command, args []string) error {
	for _, number := range args {
		if _, valid := ParsePort(number); !valid {
			return fmt.Errorf("invalid TCP port %q", number)
		}
	}
	return nil
}

func URL(number string) string {
	return "http://localhost:" + number
}

func Open(ctx context.Context, number string) error {
	return desktop.OpenURL(ctx, URL(number))
}

func PortQuery(query string) bool {
	return query != "" && strings.Trim(query, "0123456789") == ""
}
