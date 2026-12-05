# Data Model: Fix Baseline Deviations

## Entities

### TrackedFile → UntrackedFile (transition)

| Field | Before | After |
|---|---|---|
| path | `shell/zsh/conf.d/99-local.zsh` | same path, untracked, gitignored (`**/conf.d/99-local.zsh`, `.gitignore:98`) |
| path | `tool/git/config.local` | same path, untracked, gitignored (new rule in Tool Files section) |
| on-disk content | unchanged | unchanged (owner's proxy/identity keep working) |

### Template (new tracked entity)

**config.local.example**
- location: `tool/git/config.local.example`
- sections: `[filter "lfs"]` (smudge/process/required/clean), `[user]` with placeholders
- validation: parseable by `git config -f`; no real name/email
- relationship: reference for recreating `config.local` on fresh clones; consumed by no code (documentation-by-example)

### GitignoreRule (new)

- location: `.gitignore`, Tool Files section
- pattern: `tool/git/config.local`
- must not duplicate or shadow existing patterns

### EditorValidationTest (new)

- location: `tests/config-validation.bats`
- variants: vim headless load (run when `vim` present); nvim headless load (skip unless lazy.nvim pre-exists in nvim data dir); emacs batch byte-compile into temp dir (skip when `emacs` absent)
- inputs: repo files `editor/vim/vimrc`, `editor/emacs/early-init.el`, `editor/emacs/init.el`, `editor/emacs/lisp/**/*.el`, `editor/emacs/site-packages/*/*.el`
- outputs: pass/skip per binary availability; zero tree artifacts (`.elc` only in `$BATS_TEST_TMPDIR`)
- constraint: no network

### DocWording (edited)

| File | Anchor | Change |
|---|---|---|
| `setup.sh` | `:1441-1443` | `--force` help: backups for any conflicting destination |
| `README.md` | force/conflict flow (~`:408-420`, usage ~`:20`) | same phrasing |
| `CLAUDE.md` | troubleshooting (~`:69`), Option 1 comment (`:194`) | same phrasing |

### DeviationAnnotation (edited)

| Spec | Entry |
|---|---|
| `specs/001-setup-engine/spec.md` | Deviations 1 → append "Resolved by 010" |
| `specs/003-zsh-modules/spec.md` | Deviations 1 → append "Resolved by 010" |
| `specs/004-editors/spec.md` | Deviations 1 → append "Resolved by 010" |
| `specs/005-terminal-cli-tools/spec.md` | Deviations 1 → append "Resolved by 010" |

## Validation Rules

- `git ls-files` must not list either untracked path; `git check-ignore` must match both.
- `config.local.example` must parse and contain no real identity.
- New tests: pass on binaries present, skip otherwise, zero network, full suite green.
- Documentation greps must no longer scope backups to `--force`.
