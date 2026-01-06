This is my nixos config repository. It configures multiple machines. The hostnames are the filenames in nixos/machines.

A config can be tested by running:

```
nom build .\#nixosConfigurations.<hostname>.config.system.build.toplevel
```

Agents should ask for clarification/ask which of multiple options to choose
whenever multiple interpretations/options make sense.

This repo is hosted on my self-hosted forgejo code.maralorn.de not on github.


