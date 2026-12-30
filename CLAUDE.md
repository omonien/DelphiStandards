# DelphiStandards — Project Instructions

Public repository: Delphi coding standards for people (Style Guide EN/DE, Git templates, build script) and for
agents (skills under `plugins/`, published as the Claude Code marketplace `delphi-standards`).

## Project Decisions

*Assumed on 2026-12-30 from the repository as it stands; correct them if wrong.*

1. **Language** — English for skills, scripts, commit messages and this file. The Style Guide and the README exist
   in English and German and are kept in sync.
2. **Tests** — no test suite. Scripts are checked by running them against real project files.
3. **License** — MIT.
4. **Project type** — not a Delphi project (documentation, templates, agent skills).
5. **UI framework** — none.
6. **Workflow** — A (direct on `master`) for small changes; restructurings on a `feature/…` branch with one PR.
7. **External review on `master` PRs** — no.

## Source of truth

- `plugins/delphi/skills/delphi/SKILL.md` is the **normative** Delphi rule set. `Delphi Style Guide EN.md` /
  `DE.md` are the readable version of its §2 for people. A style rule changes in the skill first, then in both
  guides in the same change (`.github/workflows/docs-sync-reminder.yml` reminds after a merge).
- Section numbers in `SKILL.md` are referenced from other projects — append, never renumber.
- Everything under `plugins/` is public. No host names, IP addresses, customer names or personal defaults there;
  those live in the maintainer's private `delphi-local` skill.
- A claim about compiler or IDE behaviour is verified on a real Delphi installation before it goes into the skill
  or the guide, and the text says with which version.
- Bump `version` in the plugin's `plugin.json` **and** in `.claude-plugin/marketplace.json` when a skill changes.
- Public text that mentions Delphi, RAD Studio or Embarcadero keeps the `## Trademarks` section and the
  non-affiliation wording of the README.

## Checks

```bash
python3 -W error -m py_compile plugins/delphi/skills/delphi/scripts/*.py
python3 plugins/delphi/skills/delphi/scripts/dproj_validate.py <some.dproj> --strict
python3 plugins/delphi/skills/delphi/scripts/encoding_check.py <some-project>
```
