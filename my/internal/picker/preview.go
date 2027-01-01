package picker

type Preview struct {
	command, window, columns, binding string
}

const (
	ID        = "{1}"
	Remaining = "{s2..}"
	hidden    = "down,40%,hidden,wrap"
	visible   = "down,40%,wrap"
)

func Navigation(command string) Preview {
	return Preview{command: command, window: hidden, binding: previewBinding, columns: ""}
}

func WithID(command string) Preview {
	return Preview{command: command, window: hidden, binding: previewBinding, columns: "2.."}
}

func Logs(command string) Preview {
	return Preview{command: command, window: hidden + ",follow", binding: previewBinding, columns: "2.."}
}

func Pane(command string) Preview {
	return Preview{command: command, window: "down,12,hidden,follow", binding: previewBinding, columns: "2.."}
}

func Details() Preview {
	return Preview{command: `printf '%s\n' {2..} | tr '\t' '\n'`, window: visible, binding: "", columns: "1"}
}

func LabeledDetails() Preview {
	return Preview{command: `printf '%s\n' {3}`, window: visible, binding: "ctrl-p:toggle-preview", columns: "1,2"}
}

func (p Preview) args() []string {
	if p.command == "" {
		return nil
	}
	args := []string{"--delimiter", `\t`}
	if p.columns != "" {
		args = append(args, "--with-nth="+p.columns)
	}
	if p.binding != "" {
		args = append(args, "--with-shell", "sh -c", "--bind", p.binding)
	}
	return append(args, "--preview", p.command, "--preview-window", p.window)
}
