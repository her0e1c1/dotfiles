package diagnostics

import (
	"cmp"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"net"
	"net/netip"
	"os"
	"strconv"
	"strings"
	"unicode"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func localIP(ctx context.Context) (string, error) {
	var dialer net.Dialer
	conn, err := dialer.DialContext(ctx, "udp4", "192.0.2.1:80")
	if err != nil {
		return "", fmt.Errorf("my ip local: %w", err)
	}
	addr, ok := conn.LocalAddr().(*net.UDPAddr)
	if err := conn.Close(); err != nil {
		return "", fmt.Errorf("my ip local: %w", err)
	}
	if !ok {
		return "", errors.New("my ip local: expected a UDP address")
	}
	return addr.IP.String(), nil
}

func globalIP(ctx context.Context) (string, error) {
	const service = "https://api.ipify.org"
	address, err := process.Output(ctx, "curl", "-fsS", "--max-time", "5", service)
	if err != nil {
		return "", err
	}
	if ip, err := netip.ParseAddr(address); err != nil || !ip.Is4() {
		return "", fmt.Errorf("my ip global: invalid IPv4 address from %s", service)
	}
	return address, nil
}

func ipCommand() *cobra.Command {
	var target netip.Addr
	var asJSON bool
	command := &cobra.Command{
		Use:   "ip [IP]",
		Short: "Show local and public IPv4 addresses or look up an IP address",
		Long: `Show your local IPv4 address and IPinfo details for your public IPv4
address. If IPinfo fails, try ipify for the address and exit with status 1.
Use local or global to print just one address.

Pass an IPv4 or IPv6 address to look up only that address with IPinfo.
With --json, print all IPinfo fields and include local_ip for your own
connection. Unavailable addresses are null.`,
		Example: `  my ip
  my ip --json
  my ip 8.8.8.8
  my ip 2001:4860:4860::8888 --json`,
		Args: func(cmd *cobra.Command, args []string) error {
			if len(args) != 1 {
				return cobra.MaximumNArgs(1)(cmd, args)
			}
			ip, err := netip.ParseAddr(args[0])
			if err != nil || ip.Zone() != "" {
				return fmt.Errorf("invalid IP address %q", args[0])
			}
			target = ip
			return nil
		},
		RunE: func(cmd *cobra.Command, _ []string) error {
			if !target.IsValid() {
				return showCurrentIP(cmd.Context(), asJSON)
			}
			info, err := lookupIP(cmd.Context(), target)
			if err != nil {
				return err
			}
			return info.print(asJSON, "")
		},
	}
	command.Flags().BoolVar(&asJSON, "json", false, "Print all IP details as JSON")
	command.AddCommand(
		&cobra.Command{
			Use:   "local",
			Short: "Print the source address of outbound traffic",
			Args:  cobra.NoArgs,
			RunE:  printIP(localIP),
		},
		&cobra.Command{
			Use:   "global",
			Short: "Print the public address",
			Args:  cobra.NoArgs,
			RunE:  printIP(globalIP),
		},
	)
	return command
}

func printIP(lookup func(context.Context) (string, error)) func(*cobra.Command, []string) error {
	return func(cmd *cobra.Command, _ []string) error {
		address, err := lookup(cmd.Context())
		if err == nil {
			_, err = fmt.Println(address)
		}
		return err
	}
}

type ipInfo map[string]any

func lookupIP(ctx context.Context, target netip.Addr) (ipInfo, error) {
	const service = "https://ipinfo.io"
	args := []string{"-fsS", "--max-time", "5"}
	if target.IsValid() {
		args = append(args, service+"/"+target.String()+"/json")
	} else {
		args = append(args, "-4", service+"/json")
	}
	data, err := process.Output(ctx, "curl", args...)
	if err != nil {
		return nil, err
	}
	var info ipInfo
	decoder := json.NewDecoder(strings.NewReader(data))
	decoder.UseNumber()
	if !json.Valid([]byte(data)) || decoder.Decode(&info) != nil {
		return nil, errors.New("my ip: invalid JSON from IPinfo")
	}
	ip, err := netip.ParseAddr(info.text("ip"))
	if err != nil || (target.IsValid() && ip != target) || (!target.IsValid() && !ip.Is4()) {
		return nil, errors.New("my ip: invalid or unexpected IP address from IPinfo")
	}
	return info, nil
}

func showCurrentIP(ctx context.Context, asJSON bool) error {
	local, localErr := localIP(ctx)
	info, infoErr := lookupIP(ctx, netip.Addr{})
	if infoErr != nil {
		process.Report(infoErr)
		info = ipInfo{"ip": ipValue(globalIP(ctx))}
	}
	info["local_ip"] = ipValue(local, localErr)
	if err := info.print(asJSON, cmp.Or(local, cli.UnavailableLabel)); err != nil {
		return err
	}
	if localErr != nil || infoErr != nil {
		return process.ErrFailed
	}
	return nil
}

func ipValue(address string, err error) any {
	if err != nil {
		process.Report(err)
		return nil
	}
	return address
}

func (info ipInfo) text(key string) string {
	if value, ok := info[key].(string); ok {
		return value
	}
	return ""
}

func (info ipInfo) print(asJSON bool, local string) error {
	if asJSON {
		return json.NewEncoder(os.Stdout).Encode(info)
	}
	label := "IP:"
	if local != "" {
		label = "Global:"
	}
	for _, row := range []struct{ label, value string }{
		{"Local:", local},
		{label, cmp.Or(info.text("ip"), cli.UnavailableLabel)},
		{"Hostname:", info.text("hostname")},
		{"Country:", info.text("country")},
		{"Region:", info.text("region")},
		{"City:", info.text("city")},
		{"Org:", info.text("org")},
		{"Timezone:", info.text("timezone")},
	} {
		if row.value == "" {
			continue
		}
		if strings.ContainsFunc(row.value, unicode.IsControl) {
			row.value = strconv.Quote(row.value)
		}
		if _, err := fmt.Printf("%-11s%s\n", row.label, row.value); err != nil {
			return err
		}
	}
	return nil
}
