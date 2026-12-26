package main

import (
	"fmt"
	"net"
	"net/netip"
	"strconv"
)

func localIP() (string, error) {
	// A UDP connect asks the OS for a source address without sending a packet.
	conn, err := net.Dial("udp4", "192.0.2.1:80")
	if err != nil {
		return "", fmt.Errorf("my ip local: %w", err)
	}
	defer conn.Close()
	return conn.LocalAddr().(*net.UDPAddr).IP.String(), nil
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

func ip(_ string, args []string) error {
	if len(args) == 0 {
		local, err := localIP()
		if err != nil {
			report(err)
			local = "unavailable"
		}
		fmt.Println("Local:", local)
		global, globalErr := globalIP()
		if globalErr != nil {
			report(globalErr)
			global = "unavailable"
		}
		fmt.Println("Global:", global)
		if err != nil || globalErr != nil {
			return errFailed
		}
		return nil
	}

	var address string
	var err error
	switch {
	case len(args) == 1 && args[0] == "local":
		address, err = localIP()
	case len(args) == 1 && args[0] == "global":
		address, err = globalIP()
	default:
		return errUsage
	}
	if err == nil {
		fmt.Println(address)
	}
	return err
}
