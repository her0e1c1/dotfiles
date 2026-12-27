package main

import (
	"testing"

	"github.com/google/go-cmp/cmp"
)

func TestBuildArguments(t *testing.T) {
	for _, test := range []struct {
		name   string
		preset buildPreset
		branch string
		want   []string
	}{
		{"trigger defaults", buildPreset{Trigger: "deploy"}, "", nil},
		{"branch", buildPreset{Trigger: "deploy", Branch: "main"}, "", []string{"--branch=main"}},
		{"tag", buildPreset{Trigger: "deploy", Tag: "v1"}, "", []string{"--tag=v1"}},
		{"commit", buildPreset{Trigger: "deploy", SHA: "1234567"}, "", []string{"--sha=1234567"}},
		{"override", buildPreset{Trigger: "deploy", Tag: "v1"}, "feature/api", []string{"--branch=feature/api"}},
		{
			name: "sorted substitutions",
			preset: buildPreset{Trigger: "deploy", Substitutions: map[string]string{
				"_SERVICE": "api", "_ENV": "dev", "_LABEL": "a = b",
			}},
			want: []string{"--substitutions=_ENV=dev,_LABEL=a = b,_SERVICE=api"},
		},
		{
			name: "preserve commas, pipes and a delimiter prefix",
			preset: buildPreset{Trigger: "deploy", Substitutions: map[string]string{
				"_LIST": "a,b|c:", "_SERVICE": "api",
			}},
			want: []string{"--substitutions=^:|^_LIST=a,b|c::|_SERVICE=api"},
		},
	} {
		t.Run(test.name, func(t *testing.T) {
			got, err := test.preset.arguments(test.branch)
			if err != nil {
				t.Fatal(err)
			}
			if diff := cmp.Diff(test.want, got); diff != "" {
				t.Fatalf("trigger arguments (-want +got)\n%s", diff)
			}
		})
	}
}

func TestInvalidBuildPreset(t *testing.T) {
	for _, preset := range []buildPreset{
		{},
		{Trigger: "--project=other"},
		{Trigger: "projects/other/locations/global/triggers/deploy"},
		{Trigger: "deploy", Branch: "main", Tag: "v1"},
		{Trigger: "deploy", Tag: "v1", SHA: "abcd"},
		{Trigger: "deploy", Substitutions: map[string]string{"_A=x,_B": "test"}},
		{Trigger: "deploy", Substitutions: map[string]string{"_lower": "test"}},
	} {
		if _, err := preset.arguments(""); err == nil {
			t.Errorf("accepted invalid preset %+v", preset)
		}
	}
}
