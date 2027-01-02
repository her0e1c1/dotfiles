package curl

import (
	"context"
	"fmt"
	"net/netip"

	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

func GlobalIP(ctx context.Context) (string, error) {
	const service = "https://api.ipify.org"
	address, err := process.Output(ctx, "curl", "-fsS", "--max-time", "5", service)
	if err != nil {
		return "", err
	}
	if ip, err := netip.ParseAddr(address); err != nil || !ip.Is4() {
		return "", fmt.Errorf("my info ip global: invalid IPv4 address from %s", service)
	}
	return address, nil
}

func IPInfo(ctx context.Context, target netip.Addr) (string, error) {
	const service = "https://ipinfo.io"
	args := []string{"-fsS", "--max-time", "5"}
	if target.IsValid() {
		args = append(args, service+"/"+target.String()+"/json")
	} else {
		args = append(args, "-4", service+"/json")
	}
	return process.Output(ctx, "curl", args...)
}

func Probe(ctx context.Context, host string, port tcp.Port) (string, error) {
	return process.Output(ctx, "curl", "-q", "--noproxy", "*", "-sS", "-I", "-o", "/dev/null", "-w", "%{http_code}",
		"--max-time", "4", "-H", "Host: "+host+":"+port.String(), "http://127.0.0.1:"+port.String()+"/")
}
