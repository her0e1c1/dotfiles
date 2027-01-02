package git

func BranchLog(branch string) string {
	return "git log -5 --oneline refs/heads/" + branch + " --"
}

func WorktreeSummary(dir string) string {
	return "git -C " + dir + " log -3 --oneline --\n" +
		"git --no-optional-locks -C " + dir + " status --short --untracked-files=normal --ignore-submodules=none"
}

func CommitLogPreview(ref string) string { return "git log -10 --oneline " + ref + " --" }
