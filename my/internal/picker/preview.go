package picker

type Preview struct {
	command, window, columns string
}

const (
	ID        = "{1}"
	Remaining = "{s2..}"
	hidden    = "down,40%,hidden,wrap"
	visible   = "down,40%,wrap"
)

func Navigation(command string) Preview {
	return Preview{command: command, window: hidden, columns: ""}
}

func WithID(command string) Preview {
	return Preview{command: command, window: hidden, columns: "2.."}
}

func Logs(command string) Preview {
	return Preview{command: command, window: hidden + ",follow", columns: "2.."}
}

func Pane(command string) Preview {
	return Preview{command: command, window: "down,12,hidden,follow", columns: "2.."}
}

func Details() Preview {
	return Preview{command: `printf '%s\n' {2..} | tr '\t' '\n'`, window: visible, columns: "1"}
}

func (p Preview) args() []string {
	if p.command == "" {
		return nil
	}
	args := []string{"--delimiter", `\t`}
	if p.columns != "" {
		args = append(args, "--with-nth="+p.columns)
	}
	if p.window != visible {
		args = append(args, "--with-shell", "sh -c", "--bind", previewBinding)
	}
	return append(args, "--preview", p.command, "--preview-window", p.window)
}
