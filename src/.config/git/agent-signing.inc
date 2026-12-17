[user]
# mox: when not profile=work
	signingkey = ~/.ssh/agent-signing/id_ed25519
# mox: end
# mox: when profile=work
	signingkey = ~/.ssh/agent-signing/id_ed25519_work
# mox: for remote in "data/personal_remotes.toml"
[includeIf "hasconfig:remote.*.url:<remote.url>"]
	path = ~/.config/git/agent-signing-personal.inc
# mox: end
# mox: end
