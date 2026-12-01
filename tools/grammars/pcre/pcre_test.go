package pcre

import (
	"strings"
	"testing"
)

func TestRegexPPTruncation(t *testing.T) {
	tests := []struct {
		name    string
		pattern string
		want    string
	}{
		{"short", "abc", "\"`abc`\""},
		{"at limit", strings.Repeat("a", 32), "\"`" + strings.Repeat("a", 32) + "`\""},
		{"ASCII", strings.Repeat("a", 33), "\"`" + strings.Repeat("a", 32) + "`...\""},
		{"two-byte rune", strings.Repeat("a", 31) + "\u00e9", "\"`" + strings.Repeat("a", 31) + "`...\""},
		{"three-byte rune", strings.Repeat("a", 31) + "\u207a", "\"`" + strings.Repeat("a", 31) + "`...\""},
		{"four-byte rune", strings.Repeat("a", 30) + "\U0001f600", "\"`" + strings.Repeat("a", 30) + "`...\""},
		{"rune at boundary", strings.Repeat("a", 30) + "\u00e9b", "\"`" + strings.Repeat("a", 30) + "\u00e9`...\""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := RegexPP(tt.pattern); got != tt.want {
				t.Errorf("RegexPP() = %q, want %q", got, tt.want)
			}
		})
	}
}
