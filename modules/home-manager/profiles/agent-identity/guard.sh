# shfmt parses syntax without executing it. Inspect literal command names;
# resolving variables, aliases, eval, or commands inside scripts is out of scope.
input=$(cat)
if jq -e '.toolCall.name? == "run_command"' <<< "$input" >/dev/null; then
  antigravity=true
  command=$(jq -r '.toolCall.args.CommandLine // ""' <<< "$input")
else
  antigravity=false
  command=$(jq -r '.tool_input.command // ""' <<< "$input")
fi

profilesDir=${profilesDir:-${XDG_CONFIG_HOME:-$HOME/.config}/s6-env}
if ! syntax=$(printf '%s\n' "$command" | shfmt -ln bash --to-json 2>/dev/null); then
  reason="Could not parse this shell command. Use s6-envdir $profilesDir/github-agent for GitHub operations."
  if "$antigravity"; then
    jq -cn --arg reason "$reason" '{ decision: "ask", $reason }'
  else
    echo "$reason" >&2
  fi
  exit 0
fi

if jq -e --arg root "$profilesDir" --arg home "$HOME" '
  def literal:
    [.Parts[]? |
      if .Type == "Lit" or .Type == "SglQuoted" then .Value
      elif .Type == "DblQuoted" then literal
      else null end
    ] | if any(.[]; . == null) then null else join("") end;
  def word:
    if .Parts[0].Type == "Lit" and (.Parts[0].Value | startswith("~/"))
    then literal | if . then $home + .[1:] else null end else literal end;
  def basename: (. // "") | split("/") | last;
  def githubProfile: . == ($root + "/github-agent") or . == ($root + "/github-personal");
  any(.. | objects | select(.Type? == "CallExpr");
    [.Args[]? | word]
    | if .[0] == "command" then
        .[1:] | if .[0] == "-p" then .[1:] else . end
        | if .[0] == "--" then .[1:] else . end
      else . end
    | if (.[0] | basename) == "s6-envdir" then
        if (.[1] // "" | startswith("-")) then
          # In particular, -I can run a helper even when its profile is missing.
          any(.[2:][]; githubProfile or basename == "gh")
        else (.[1] | githubProfile | not) and (.[2] | basename) == "gh" end
      else (.[0] | basename) == "gh" end
  )
' <<< "$syntax" >/dev/null; then
  reason="Use s6-envdir $profilesDir/github-agent gh for GitHub. Select github-personal only with explicit user authorization for this action."
  if "$antigravity"; then
    jq -cn --arg reason "$reason" '{ decision: "deny", $reason }'
    exit 0
  fi
  echo "$reason" >&2
  exit 2
fi

if "$antigravity"; then
  # Antigravity requires a decision from every PreToolUse hook. `ask` keeps its
  # normal command-permission flow and continues to respect prior user grants.
  jq -cn '{ decision: "ask" }'
fi
