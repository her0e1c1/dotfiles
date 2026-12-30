package main

import (
	"slices"
	"testing"
)

func TestSnippetWords(t *testing.T) {
	for line, want := range map[string][]string{
		`cp 'two words' a\ b "" `:         {"cp", "two words", "a b", ""},
		`echo "$HOME" $(echo a b) ~ *.go`: {"echo", "$HOME", "$(echo a b)", "~", "*.go"},
		`echo 'unfinished`:                {"echo", "'unfinished"},
	} {
		if got := snippetWords(line); !slices.Equal(got, want) {
			t.Errorf("snippetWords(%q) = %q, want %q", line, got, want)
		}
	}
}

func TestSnippetArguments(t *testing.T) {
	for line, want := range map[string][]string{
		"docker run --name mysql-dev -p 3306:3306": {
			"arg1=run", "name=mysql-dev", "p=3306:3306",
		},
		"gcp build-trigger deploy --substitutions=_ENV=dev,_TAG=tag": {
			"arg1=build-trigger", "arg2=deploy", "_ENV=dev", "_TAG=tag",
		},
		`cp 日本語 "two words" --to='a b' --other c\ d`: {
			"arg1=日本語", "arg2=two words", "to=a b", "other=c d",
		},
		`ls *.go ~/bin '*.go' --labels='a=one,b=two'`:                         {"arg3=*.go", "labels=a=one,b=two"},
		`echo {foo} "$HOME" $(echo hi) <(ls) --arg={bar} --labels=a={x},b=ok`: {"b=ok"},
		`echo 'unfinished`: nil,
	} {
		args := snippetArguments(line)
		got := make([]string, 0, len(args))
		for _, arg := range args {
			got = append(got, arg.name+"="+arg.value)
			raw := line[arg.start:arg.end]
			if words := snippetWords(raw); !slices.Equal(words, []string{arg.value}) {
				t.Errorf("%q: invalid range %q for %q", line, raw, arg.value)
			}
		}
		if !slices.Equal(got, want) {
			t.Errorf("snippetArguments(%q) = %q, want %q", line, got, want)
		}
	}
}
