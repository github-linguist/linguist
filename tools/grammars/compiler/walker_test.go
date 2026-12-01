package compiler

import "testing"

func TestWalkSkipsNilRules(t *testing.T) {
	ruleJSON := `{
		"scopeName":"source.test",
		"patterns":[null,{"include":"missing.scope"}],
		"captures":{"1":null},
		"beginCaptures":{"2":null},
		"whileCaptures":{"3":null},
		"endCaptures":{"4":null},
		"repository":{"nested":null},
		"injections":{"L:test":null}
	}`
	rule, _, err := ConvertProto("test.json", ".json", []byte(ruleJSON))
	if err != nil {
		t.Fatal(err)
	}
	repo := newRepository("test")
	repo.AddFile("test.json", rule, nil)

	repo.FixRules(map[string]bool{})

	if len(repo.Errors) != 1 {
		t.Fatalf("got %d errors, want 1: %v", len(repo.Errors), repo.Errors)
	}
	missingInclude, ok := repo.Errors[0].(*MissingIncludeError)
	if !ok {
		t.Fatalf("got error %T, want *MissingIncludeError", repo.Errors[0])
	}
	if missingInclude.Include != "missing.scope" {
		t.Errorf("missing include = %q, want missing.scope", missingInclude.Include)
	}
}
