//go:build linux

package main

import (
	"slices"
	"testing"
)

func TestTermCommandParse(t *testing.T) {
	for _, tt := range []struct {
		name      string
		args      []string
		wantWS    string
		wantArgs  []string
		wantError bool
	}{
		{
			name:     "no args",
			args:     nil,
			wantWS:   "",
			wantArgs: nil,
		},
		{
			name:     "workspace flag and terminal args",
			args:     []string{"-workspace", "scratch", "--", "--class", "scratchpad_largeTerminal", "-e", "htop"},
			wantWS:   "scratch",
			wantArgs: []string{"--class", "scratchpad_largeTerminal", "-e", "htop"},
		},
		{
			name:     "passthrough only",
			args:     []string{"--", "--class", "foo"},
			wantWS:   "",
			wantArgs: []string{"--class", "foo"},
		},
		{
			name:      "unknown flag without separator",
			args:      []string{"--class", "foo"},
			wantError: true,
		},
	} {
		t.Run(tt.name, func(t *testing.T) {
			cmd := newTermCommand()
			err := cmd.Parse(prepareArgs(append([]string{"term"}, tt.args...))[1:])
			if tt.wantError {
				if err == nil {
					t.Fatalf("Parse(%q) succeeded, want error", tt.args)
				}
				return
			}
			if err != nil {
				t.Fatalf("Parse(%q) failed: %v", tt.args, err)
			}
			if got := cmd.FlagSet.Lookup("workspace").Value.String(); got != tt.wantWS {
				t.Errorf("workspace = %q, want %q", got, tt.wantWS)
			}
			if got := cmd.FlagSet.Args(); !slices.Equal(got, tt.wantArgs) {
				t.Errorf("args = %q, want %q", got, tt.wantArgs)
			}
		})
	}
}

func TestRemoteControlName(t *testing.T) {
	for _, tt := range []struct {
		w     Workspace
		taken []string
		want  string
	}{
		{"dpg@x.bot", nil, "dpg@x.bot"},
		{"dpg@x.bot", []string{"other.bot"}, "dpg@x.bot"},
		{"dpg@x.bot", []string{"dpg@x.bot"}, "dpg@x.bot+2"},
		{"dpg@x.bot", []string{"dpg@x.bot", "dpg@x.bot+2"}, "dpg@x.bot+3"},
		{"dpg@x.bot", []string{"dpg@x.bot", "dpg@x.bot+3"}, "dpg@x.bot+2"},
		{"dpg@x.bot", []string{"dpg@x.bot+2"}, "dpg@x.bot"},
		{"a/b.bot", []string{"a_b.bot"}, "a_b.bot+2"},
	} {
		if got := remoteControlName(tt.w, tt.taken); got != tt.want {
			t.Errorf("remoteControlName(%q, %q) = %q, want %q", tt.w, tt.taken, got, tt.want)
		}
	}
}
