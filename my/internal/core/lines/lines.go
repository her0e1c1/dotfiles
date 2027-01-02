package lines

func Unique(values []string) []string {
	seen := make(map[string]bool)
	var result []string
	for _, v := range values {
		if v != "" && !seen[v] {
			seen[v] = true
			result = append(result, v)
		}
	}
	return result
}
