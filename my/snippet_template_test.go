package main

import (
	"os/exec"
	"slices"
	"strings"
	"testing"
)

func TestSnippetReferences(t *testing.T) {
	for _, tc := range []struct {
		line string
		want []string
	}{
		{
			`gcp build-trigger {trigger} --substitutions=_ENV={env},_TAG={tag} --branch="{env}"`,
			[]string{"trigger", "env", "tag"},
		},
		{
			`kubectl get pods -n {namespace} | awk '{print $1}' | grep "{prefix}-{name}"`,
			[]string{"namespace", "prefix", "name"},
		},
		{`GCP_TARGET={target} gcp build-trigger {_build-1} && echo {target}`, []string{"target", "_build-1"}},
		{`printf %s '${x}' '{s}' ${env} "${tag}" \{escaped} \${literal} "\{other}" # {comment}`, nil},
		{`printf %s {1x} {a/b} {a,b} {} {x.y} {-name} \\{yes}`, []string{"yes"}},
		{`{cmd} {arg} | {other} {arg}`, []string{"arg"}},
		{`echo $(echo {nested}) ${var:-{default}} >{out}`, nil},
		{"cat <<EOF\n{ignored}\nEOF\necho {ok}", []string{"ok"}},
	} {
		got, err := snippetReferences(tc.line)
		if err != nil || !slices.Equal(got, tc.want) {
			t.Errorf("snippetReferences(%q) = %v, %v, want %v", tc.line, got, err, tc.want)
		}
	}
}

func TestRenderSnippetShellArguments(t *testing.T) {
	value := "a ' \" ; printf injected; $(printf executed) `printf unsafe` \\ $HOME *\n{next}"
	values := map[string]string{"value": value, "next": "日本語", "empty": ""}
	line := `v={value}; printf '%s\0' "$v" {value} "a{value}b" --substitutions=_ENV={value},_TAG={next} {empty} '{value}'`
	rendered, err := renderSnippet(line, values)
	if err != nil {
		t.Fatal(err)
	}
	cmd := exec.CommandContext(t.Context(), "bash", "--noprofile", "--norc")
	cmd.Stdin = strings.NewReader(rendered)
	got, err := cmd.CombinedOutput()
	want := strings.Join([]string{
		value, value, "a" + value + "b", "--substitutions=_ENV=" + value + ",_TAG=日本語", "", "{value}", "",
	}, "\x00")
	if err != nil || string(got) != want {
		t.Errorf("bash output for %q = %q, %v, want %q", rendered, got, err, want)
	}
}

func TestRenderSnippetPreservesShellSyntax(t *testing.T) {
	line := "kubectl get 日本語 \\\n  -n {namespace} | awk '{print $1}' # {other}"
	got, err := renderSnippet(line, map[string]string{"namespace": "a b"})
	want := "kubectl get 日本語 \\\n  -n 'a b' | awk '{print $1}' # {other}"
	if err != nil || got != want {
		t.Errorf("renderSnippet() = %q, %v, want %q", got, err, want)
	}
}

func TestRenderSnippetErrors(t *testing.T) {
	for _, line := range []string{`echo {missing}`, `echo "{value}`, "echo \x00", "echo {nul}"} {
		if got, err := renderSnippet(line, map[string]string{"nul": "\x00"}); err == nil || got != "" {
			t.Errorf("renderSnippet(%q) = %q, %v, want an error", line, got, err)
		}
	}
}
