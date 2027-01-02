package pr

import "testing"

func TestParseNumber(t *testing.T) {
	for _, number := range []string{"1", "42", "12345"} {
		if got, err := parseNumber(number); err != nil || got != number {
			t.Errorf("parseNumber(%q) = %q, %v", number, got, err)
		}
	}
	for _, number := range []string{"", "0", "01", "+2", "-1", "1/../2", "1\n", "999999999999999999999"} {
		if _, err := parseNumber(number); err == nil {
			t.Errorf("parseNumber(%q) succeeded", number)
		}
	}
}
