// purell SETTINGS.json URLS.json OUT
package main

import (
	"encoding/json"
	"os"

	"github.com/PuerkitoBio/purell"
)

type setting struct {
	Id, Tool string
	Args     map[string]any
}

func main() {
	var s []setting
	var urls []string
	b, _ := os.ReadFile(os.Args[1])
	if json.Unmarshal(b, &s) != nil {
		os.Exit(3)
	}
	b, _ = os.ReadFile(os.Args[2])
	if json.Unmarshal(b, &urls) != nil {
		os.Exit(3)
	}
	safe := purell.FlagsSafe | purell.FlagRemoveDotSegments | purell.FlagRemoveFragment | purell.FlagRemoveEmptyPortSeparator
	flags := map[string]purell.NormalizationFlags{"safe": safe, "greedy": purell.FlagsUnsafeGreedy | purell.FlagRemoveEmptyPortSeparator,
		"add": purell.FlagsUnsafeNonGreedy | purell.FlagRemoveEmptyPortSeparator}
	out, _ := os.Create(os.Args[3])
	e := json.NewEncoder(out)
	e.SetEscapeHTML(false)
	for _, x := range s {
		if x.Tool != "purell" {
			continue
		}
		a := []any{}
		for _, u := range urls {
			r, err := purell.NormalizeURLString(u, flags[x.Args["flags"].(string)])
			if err != nil {
				a = append(a, map[string]string{"refused": err.Error()})
			} else {
				a = append(a, r)
			}
		}
		if e.Encode(map[string]any{"id": x.Id, "answer": a}) != nil {
			os.Exit(3)
		}
	}
}
