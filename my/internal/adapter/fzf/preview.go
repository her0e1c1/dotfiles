package fzf

type Preview struct {
	command, window, columns, label string
}

const (
	ID        = "{1}"
	Remaining = "{s2..}"
	hidden    = "down,40%,hidden,wrap"
	visible   = "down,40%,wrap"
	shown     = "preview"
)

func Navigation(command string) Preview {
	return Preview{command: command, window: hidden, label: shown, columns: ""}
}

func WithID(command string) Preview {
	return Preview{command: command, window: hidden, label: shown, columns: "2.."}
}

func Logs(command string) Preview {
	return Preview{command: command, window: hidden + ",follow", label: "logs", columns: "2.."}
}

func Pane(command string) Preview {
	return Preview{command: command, window: "down,12,hidden,follow", label: shown, columns: "2.."}
}

func Details() Preview {
	return Preview{command: `printf '%s\n' {2..} | tr '\t' '\n'`, window: visible, label: "", columns: "1"}
}

func LabeledDetails() Preview {
	return Preview{command: `printf '%s\n' {3}`, window: visible, label: shown, columns: "1,2"}
}

func DirectoryListing(dir string) string {
	return "ls -A -- " + dir
}

func (p Preview) args() []string {
	if p.command == "" {
		return nil
	}
	args := []string{"--delimiter", `\t`}
	if p.columns != "" {
		args = append(args, "--with-nth="+p.columns)
	}
	if p.label != "" {
		args = append(args, "--with-shell", "sh -c", "--bind", string(previewKey)+":toggle-preview")
	}
	return append(args, "--preview", p.command, "--preview-window", p.window)
}
