package compiler

import (
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"testing"
)

func TestLoadFromFilesystemHonorsGrammarRoot(t *testing.T) {
	root := t.TempDir()
	const source = "vendor/grammars/vscode-kcl"
	// The first file is in IgnoredFiles. The second is an unbuilt source.
	for _, name := range []string{"syntaxes/toml.tmLanguage.json", "src/original.tmLanguage", "syntaxes/valid.json"} {
		file := filepath.Join(root, source, name)
		if err := os.MkdirAll(filepath.Dir(file), 0755); err != nil {
			t.Fatal(err)
		}
		data := "not a grammar"
		if name == "syntaxes/valid.json" {
			data = `{"name":"Valid","scopeName":"source.example","patterns":[]}`
		}
		if err := os.WriteFile(file, []byte(data), 0644); err != nil {
			t.Fatal(err)
		}
	}
	repo := LoadFromFilesystem(root, source)
	if len(repo.Errors) != 0 || len(repo.Files) != 1 || repo.Files["source.example"] == nil {
		t.Fatalf("expected just the valid grammar, got %v and %v", repo.Scopes(), repo.Errors)
	}
}

func TestFindGrammarsOrdersDuplicateScopes(t *testing.T) {
	root := t.TempDir()
	dir := filepath.Join(root, "syntaxes")
	if err := os.Mkdir(dir, 0755); err != nil {
		t.Fatal(err)
	}
	const count = 32
	for i := count - 1; i >= 0; i-- {
		file := filepath.Join(dir, fmt.Sprintf("variant%02d.json", i))
		data := fmt.Sprintf(`{"name":"Variant %d","scopeName":"source.shared","patterns":[]}`, i)
		if err := os.WriteFile(file, []byte(data), 0644); err != nil {
			t.Fatal(err)
		}
	}
	loader := fsLoader{abspath: root}
	files, err := loader.findGrammars()
	if err != nil {
		t.Fatal(err)
	}
	if len(files) != count || !sort.StringsAreSorted(files) {
		t.Fatalf("expected %d grammar paths in lexical order", count)
	}
	repo := LoadFromFilesystem(filepath.Dir(root), filepath.Base(root))
	file := repo.Files["source.shared"]
	if len(repo.Errors) != 0 || file == nil || file.Rule.Name != "Variant 0" {
		t.Fatalf("expected the first path for the shared scope, got %v and %v", file, repo.Errors)
	}
}
