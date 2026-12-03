//go:build linux

package main

import (
	"context"
	"errors"
	"flag"
	"log"
	"maps"
	"os"
	"os/exec"
	"slices"
	"strconv"
	"strings"

	critty "github.com/go-pa/critty-ipc"
	"github.com/peterbourgon/ff/v3/ffcli"
)

// terminals are the terminal emulators runTerm starts, in order of preference.
var terminals = []string{"critty", "alacritty", "kitty", "urxvt", "ptyxis", "xterm"}

var (
	// remoteControlSuffixes are the suffixes of the workspaces whose terminals
	// accept remote control.
	remoteControlSuffixes = []string{"bot", "logs", "test"}
	alwaysRemoteControl   = true
)

func newTermCommand() *ffcli.Command {
	fs := flag.NewFlagSet("ws term", flag.ContinueOnError)
	workspace := fs.String("workspace", "", "set WS_WORKSPACE to `name` instead of the current workspace")
	return &ffcli.Command{
		Name:       "term",
		ShortUsage: "ws term [-workspace name] [-- terminal arguments]",
		ShortHelp:  "start a terminal emulator in the current workspace",
		LongHelp: `Term starts the first terminal emulator found in $PATH, passing it any
arguments after -- unparsed. It sets WS_WORKSPACE to the current workspace
(or -workspace if given), where the terminal opens. On a workspace with a
suffix in .bot, .logs, or .test it lets critty accept remote control.`,
		FlagSet:   fs,
		UsageFunc: commandUsage,
		Exec: func(ctx context.Context, args []string) error {
			return runTerm(Workspace(*workspace), args)
		},
	}
}

// runTerm starts the first terminal emulator found in $PATH, passing it args
// unparsed. It sets WS_WORKSPACE to workspace if non-empty, or else the
// current workspace, where the terminal opens; see [contextWorkspace]. On a
// workspace with a suffix in remoteControlSuffixes it lets critty accept
// remote control; see [remoteControlName].
func runTerm(workspace Workspace, args []string) error {
	vlog("term: starting terminal with args %v", args)
	env := make(map[string]string)
	w := workspace
	if w != "" {
		vlog("term: using workspace override %q", w)
	} else if cur, err := currentWorkspace(); err != nil {
		vlog("term: failed to get current workspace: %v", err)
		log.Print(err)
	} else {
		vlog("term: current workspace is %q", cur)
		w = cur
	}
	if w != "" {
		env["WS_WORKSPACE"] = string(w)
		if suffix, _ := w.suffix(); os.Getenv("CRITTY_REMOTE_CONTROL") == "" &&
			(alwaysRemoteControl || slices.Contains(remoteControlSuffixes, suffix)) {
			vlog("term: setting up remote control environment for workspace %q (suffix: %q)", w, suffix)
			maps.Copy(env, remoteControlEnv(w))
		}
	}
	for i, name := range terminals {
		if path, err := exec.LookPath(name); err == nil {
			if i > 0 {
				vlog("term: preferred terminal %q not found in $PATH; falling back to %q (%s)", terminals[0], name, path)
			} else {
				vlog("term: using preferred terminal %q (%s)", name, path)
			}
			return execLauncher(append([]string{name}, args...), env)
		} else {
			if i == 0 {
				vlog("term: preferred terminal %q not found in $PATH: %v", name, err)
			} else {
				vlog("term: fallback terminal %q not found in $PATH: %v", name, err)
			}
		}
	}
	vlog("term: no terminal found in $PATH (%s)", strings.Join(terminals, ", "))
	return errors.New("no terminal found: " + strings.Join(terminals, ", "))
}

// remoteControlEnv returns the environment that makes critty accept remote
// control under a name for workspace w that no running critty uses.
func remoteControlEnv(w Workspace) map[string]string {
	taken, err := critty.RemoteControlNames()
	if err != nil {
		vlog("term: failed to query critty remote control names: %v", err)
		log.Print(err)
		return nil
	}
	name := remoteControlName(w, taken)
	vlog("term: assigned critty remote control name %q", name)
	return map[string]string{"CRITTY_REMOTE_CONTROL": name}
}

// remoteControlName returns the remote control name for a terminal on
// workspace w that is not in taken: the file name of w for the first
// terminal, then <file name>+2, +3 and so on, the lowest number free.
func remoteControlName(w Workspace, taken []string) string {
	base := w.fileName()
	name := base
	for n := 2; slices.Contains(taken, name); n++ {
		name = base + "+" + strconv.Itoa(n)
	}
	return name
}
