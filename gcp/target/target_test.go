package main

import (
	"slices"
	"strings"
	"testing"

	"github.com/google/go-cmp/cmp"
)

func TestTargetEnvironment(t *testing.T) {
	target := gcpTarget{Project: "demo-project", Location: "global"}
	target.SQL.Password = "spaces ' and $dollars = and \nnewlines"
	target.GKE.Cluster = "cluster"
	parent := []string{
		"PATH=/usr/bin", "DELETE_ENABLED=ON", "CLOUDSDK_CORE_PROJECT=override",
		"MYSQL_USER=stale", "MYSQL_PWD=bad", "CLUSTER_NAME=old",
	}
	for _, sql := range []bool{false, true} {
		got := target.environment(slices.Clone(parent), sql)
		want := []string{
			"PATH=/usr/bin", "CLOUDSDK_CORE_PROJECT=override", "GOOGLE_CLOUD_PROJECT=demo-project", "DEFAULT_LOCATION=global",
		}
		if sql {
			want = append(want, "MYSQL_PWD="+target.SQL.Password)
		} else {
			want = append(want, "CLUSTER_NAME=cluster")
		}
		slices.Sort(got)
		slices.Sort(want)
		if diff := cmp.Diff(want, got); diff != "" {
			t.Errorf("SQL=%v, environment (-want +got)\n%s", sql, diff)
		}
	}
	if strings.Contains(target.status(), target.SQL.Password) {
		t.Error("status exposed the password")
	}
}
