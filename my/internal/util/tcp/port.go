package tcp

import (
	"context"
	"fmt"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/spf13/cobra"
)

type Port uint16

func ParsePort(number string) (Port, error) {
	n, err := strconv.ParseUint(number, 10, 16)
	if err != nil || number[0] == '0' {
		return 0, fmt.Errorf("invalid TCP port %q", number)
	}
	return Port(n), nil
}

func (p Port) String() string {
	return strconv.FormatUint(uint64(p), 10)
}

func Args(count cobra.PositionalArgs, port *Port) cobra.PositionalArgs {
	return func(cmd *cobra.Command, args []string) error {
		if err := count(cmd, args); err != nil || len(args) == 0 {
			return err
		}
		parsed, err := ParsePort(args[0])
		*port = parsed
		return err
	}
}

type Flag struct{ Port *Port }

func (f Flag) String() string { return f.Port.String() }

func (Flag) Type() string { return "string" }

func (f Flag) Set(number string) error {
	parsed, err := ParsePort(number)
	*f.Port = parsed
	return err
}

func URL(port Port) string {
	return "http://localhost:" + port.String()
}

func Open(ctx context.Context, port Port) error {
	return desktop.OpenURL(ctx, URL(port))
}

func PortQuery(query string) bool {
	return query != "" && strings.Trim(query, "0123456789") == ""
}
