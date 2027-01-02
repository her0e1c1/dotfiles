package watch

import (
	"context"
	"errors"
	"fmt"
	"os"
	"strings"
	"time"
	"unicode"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"golang.org/x/sys/unix"
	"golang.org/x/term"
)

type view struct {
	sh      shell.Shell
	pick    fzf.Picker
	here    bool
	rows    []row
	current int
	changed map[string]bool
}

func (v *view) update(rows []row) {
	previous := make(map[string]string)
	for _, item := range v.rows {
		previous[item.key] = item.text
	}
	v.changed = make(map[string]bool)
	if len(v.rows) > 0 {
		key := v.rows[v.current].key
		v.current = 0
		for i, item := range rows {
			if item.key == key {
				v.current = i
			}
			v.changed[item.key] = previous[item.key] != item.text
		}
	}
	v.rows = rows
}

func clean(text string) string {
	return strings.Map(func(r rune) rune {
		if unicode.IsControl(r) {
			return ' '
		}
		return r
	}, text)
}

func (v *view) line(i, width int) string {
	item := v.rows[i]
	cursor, mark := " ", " "
	if i == v.current {
		cursor = ">"
	}
	if v.changed[item.key] {
		mark = "!"
	}
	line := cursor + mark + " " + clean(item.text)
	if width > 0 && len([]rune(line)) > width {
		return string([]rune(line)[:width])
	}
	return line
}

func (v *view) render(interactive bool) error {
	var out strings.Builder
	if !interactive {
		for _, item := range v.rows {
			out.WriteString(clean(item.text) + "\n")
		}
	} else {
		width, height, err := term.GetSize(int(os.Stdout.Fd()))
		if err != nil || height <= 1 {
			height = len(v.rows) + 1
		}
		capacity := height - 1
		start := max(0, v.current+1-capacity)
		out.WriteString(clearScreen)
		for i := start; i < min(len(v.rows), start+capacity); i++ {
			out.WriteString(v.line(i, width-1) + "\r\n")
		}
		if v.here {
			out.WriteString("↑↓ select   Tab section   Enter act   r refresh   q quit")
		} else {
			out.WriteString("↑↓ select   Enter cd   d diff   t tmux   o open   r refresh   q quit")
		}
	}
	_, err := fmt.Print(out.String())
	return err
}

func readKey(timeout time.Duration) (byte, error) {
	input := []unix.PollFd{{Fd: 0, Events: unix.POLLIN}}
	const maxWait = time.Hour
	n, err := unix.Poll(input, int(min(timeout, maxWait).Milliseconds()))
	if errors.Is(err, unix.EINTR) || n == 0 && err == nil {
		return 0, nil
	}
	if err != nil {
		return 0, err
	}
	var data [1]byte
	_, err = os.Stdin.Read(data[:])
	return data[0], err
}

func (v *view) nextSection() {
	section, _, _ := strings.Cut(v.rows[v.current].key, "\x00")
	for i := v.current + 1; i < len(v.rows); i++ {
		next, _, _ := strings.Cut(v.rows[i].key, "\x00")
		if next != section {
			v.current = i
			return
		}
	}
	v.current = 0
}

func (v *view) move(key byte) bool {
	switch key {
	case 'j', 'B':
		v.current = (v.current + 1) % len(v.rows)
	case 'k', 'A':
		v.current = (v.current + len(v.rows) - 1) % len(v.rows)
	case '\t':
		v.nextSection()
	default:
		return false
	}
	return true
}

func (v *view) input(deadline time.Time) (byte, error) {
	for time.Now().Before(deadline) {
		key, err := readKey(time.Until(deadline))
		if err != nil {
			return 0, err
		}
		if v.accept(key) {
			return key, nil
		}
		if v.move(key) {
			if err := v.render(true); err != nil {
				return 0, err
			}
		}
	}
	return 'r', nil
}

func (v *view) wait(interval time.Duration) (byte, error) {
	fd := int(os.Stdin.Fd())
	state, err := term.MakeRaw(fd)
	if err != nil {
		return 0, err
	}
	key, err := v.input(time.Now().Add(interval))
	return key, errors.Join(err, term.Restore(fd, state))
}

func monitor(
	ctx context.Context, pick fzf.Picker, sh shell.Shell,
	here bool, interval time.Duration, once bool,
) error {
	interactive := !once && term.IsTerminal(int(os.Stdout.Fd())) && term.IsTerminal(int(os.Stdin.Fd()))
	v := view{}
	v.here, v.pick, v.sh = here, pick, sh
	for {
		rows, err := v.snapshot(ctx)
		if err != nil {
			return err
		}
		v.update(rows)
		err = v.render(interactive)
		if err != nil || once {
			return err
		}
		key, err := v.next(ctx, interval, interactive)
		if err != nil {
			return err
		}
		if key != 'r' {
			err = v.finish(ctx, key)
			if fzf.Canceled(err) {
				return nil
			}
			return err
		}
	}
}

func (v *view) finish(ctx context.Context, key byte) error {
	if _, err := fmt.Println(); err != nil {
		return err
	}
	if key == '\r' || key == '\n' {
		return v.rows[v.current].action(ctx)
	}
	return worktreeAction(ctx, v.rows[v.current].key, key)
}

func (v *view) next(ctx context.Context, interval time.Duration, interactive bool) (byte, error) {
	if interactive {
		return v.wait(interval)
	}
	select {
	case <-ctx.Done():
		return 0, ctx.Err()
	case <-time.After(interval):
		return 'r', nil
	}
}

func (v *view) accept(key byte) bool {
	switch key {
	case 'q', '\x03', 'r':
		return true
	case '\r', '\n':
		return v.rows[v.current].action != nil
	case 't', 'd', 'o':
		return !v.here && v.rows[v.current].action != nil
	}
	return false
}
