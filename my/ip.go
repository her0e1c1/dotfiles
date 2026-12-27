package main

import (
	"errors"
	"fmt"
	"net"
	"net/netip"
	"strconv"

	"github.com/spf13/cobra"
)

func localIP() (string, error) {
	conn, err := net.Dial("udp4", "192.0.2.1:80")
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

func globalIP() (string, error) {
	settings, err := loadSettings()
	if err != nil {
		return "", err
	}
	address, err := output("curl", "-fsS", "--max-time", strconv.Itoa(settings.IPTimeout), settings.IPURL)
	if err != nil {
		return "", err
	}
	if ip, err := netip.ParseAddr(address); err != nil || !ip.Is4() {
		return "", fmt.Errorf("my ip global: invalid IPv4 address from %s", settings.IPURL)
	}
	return address, nil
}

func ipCommand() *cobra.Command {
	command := &cobra.Command{
		Use:   "ip",
		Short: "Show the local and public IPv4 addresses",
		Args:  cobra.NoArgs,
		RunE:  bothIPs,
	}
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

func printIP(lookup func() (string, error)) func(*cobra.Command, []string) error {
	return func(*cobra.Command, []string) error {
		address, err := lookup()
		if err == nil {
			_, err = fmt.Println(address)
		}
		return err
	}
}

func bothIPs(*cobra.Command, []string) error {
	local, err := localIP()
	if err != nil {
		report(err)
		local = "unavailable"
	}
	if _, writeErr := fmt.Println("Local:", local); writeErr != nil {
		return writeErr
	}
	global, globalErr := globalIP()
	if globalErr != nil {
		report(globalErr)
		global = "unavailable"
	}
	if _, writeErr := fmt.Println("Global:", global); writeErr != nil {
		return writeErr
	}
	if err != nil || globalErr != nil {
		return errFailed
	}
	return nil
}
