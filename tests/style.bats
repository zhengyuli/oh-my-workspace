#!/usr/bin/env bats
# style.bats — self-tests for the mechanical style gate (bin/style-check)

REPO_ROOT="${BATS_TEST_DIRNAME}/.."

setup() {
  FIXTURE_DIR="$(mktemp -d)"
}

teardown() {
  rm -rf "$FIXTURE_DIR"
}

# Minimal valid TOML header for fixtures.
_write_fixture() {
  local -r body="$1"
  cat > "${FIXTURE_DIR}/f.toml" <<EOF
# f.toml -*- mode: toml; -*-
# Time-stamp: <2026-12-05 00:00:00 Friday by zhengyu.li>
#
${body}
EOF
}

@test "style-check passes on the current tree" {
  run "${REPO_ROOT}/bin/style-check"
  (( status == 0 ))
}

@test "style-check fails on an end-of-line comment" {
  _write_fixture 'key = "v" # trailing comment'
  run "${REPO_ROOT}/bin/style-check" "${FIXTURE_DIR}/f.toml"
  (( status == 1 ))
  [[ "$output" == *'end-of-line comment'* ]]
  [[ "$output" == *'f.toml:4'* ]]
}

@test "style-check fails on a malformed delimiter" {
  # 78-char closing delimiter (one dash short) + no blank line after it
  local dashes
  dashes=$(printf -- '-%.0s' $(seq 1 76))
  printf '# f.toml -*- mode: toml; -*-\n# Time-stamp: <x>\n# -----------------------------------------------------------------------------\n# Section\n# %s\nkey = 1\n' "$dashes" > "${FIXTURE_DIR}/f.toml"
  run "${REPO_ROOT}/bin/style-check" "${FIXTURE_DIR}/f.toml"
  (( status == 1 ))
  [[ "$output" == *'delimiter length 78'* ]]
  [[ "$output" == *'missing blank line'* ]]
}

@test "style-check fails on missing header" {
  printf 'key = "v"\n' > "${FIXTURE_DIR}/f.toml"
  run "${REPO_ROOT}/bin/style-check" "${FIXTURE_DIR}/f.toml"
  (( status == 1 ))
  [[ "$output" == *'missing mode declaration'* ]]
}

@test "pre-commit hook is installed (bin/install-hooks)" {
  if [[ ! -L ".git/hooks/pre-commit" ]]; then
    skip "hooks not installed (run: bin/install-hooks)"
  fi
  local target
  target=$(readlink ".git/hooks/pre-commit")
  [[ "$target" == *bin/hooks/pre-commit ]]
}
