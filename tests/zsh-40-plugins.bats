#!/usr/bin/env bats
# zsh-40-plugins.bats — tests for conf.d/40-plugins.zsh

load "helpers/zsh-helper"

setup() { setup_zsh_env; }
teardown() { teardown_zsh_env; }

MODULE="${BATS_TEST_DIRNAME}/../shell/zsh/conf.d/40-plugins.zsh"

@test "ZINIT_INITIALIZED guard prevents double load" {
  run_zsh_raw "
    typeset -g ZINIT_INITIALIZED=1
    source \"${MODULE}\"
    [[ -z \"\${ZINIT_HOME:-}\" ]]
  "
  (( status == 0 ))
}

@test "ZINIT_HOME points to XDG data dir" {
  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    mkdir -p \"\$XDG_DATA_HOME/zinit/zinit.git\"
    echo '# stub' > \"\$XDG_DATA_HOME/zinit/zinit.git/zinit.zsh\"
    source \"${MODULE}\"
    print \$ZINIT_HOME
  "
  [[ "$output" == *"/.local/share/zinit/zinit.git" ]]
}

@test "returns 1 when zinit.zsh missing" {
  # Create a fake git that always fails so clone doesn't hang
  local fake_bin="${BATS_TEST_TMPDIR}/fake-bin"
  mkdir -p "$fake_bin"
  printf '#!/bin/sh\nexit 1\n' > "$fake_bin/git"
  chmod +x "$fake_bin/git"

  run_zsh_raw "
    export PATH=\"${fake_bin}:/usr/bin:/bin\"
    source \"${MODULE}\"
  "
  (( status == 1 ))
}

@test "ZINIT_INITIALIZED set after successful load" {
  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    mkdir -p \"\$XDG_DATA_HOME/zinit/zinit.git\"
    echo '# stub' > \"\$XDG_DATA_HOME/zinit/zinit.git/zinit.zsh\"
    source \"${MODULE}\" 2>/dev/null
    print \$ZINIT_INITIALIZED
  "
  [[ "$output" == *"1"* ]]
}

@test "ZINIT ZCOMPDUMP_PATH uses XDG cache" {
  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    mkdir -p \"\$XDG_DATA_HOME/zinit/zinit.git\"
    echo '# stub' > \"\$XDG_DATA_HOME/zinit/zinit.git/zinit.zsh\"
    source \"${MODULE}\"
    print \${ZINIT[ZCOMPDUMP_PATH]}
  "
  [[ "$output" == *"/.cache/zsh/zcompdump" ]]
}

@test "ZSH_AUTOSUGGEST_STRATEGY includes history" {
  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    mkdir -p \"\$XDG_DATA_HOME/zinit/zinit.git\"
    echo '# stub' > \"\$XDG_DATA_HOME/zinit/zinit.git/zinit.zsh\"
    source \"${MODULE}\"
    print \${ZSH_AUTOSUGGEST_STRATEGY[@]}
  "
  [[ "$output" == *"history"* ]]
}

@test "HISTORY_SUBSTRING_SEARCH_HIGHLIGHT_FOUND set" {
  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    mkdir -p \"\$XDG_DATA_HOME/zinit/zinit.git\"
    echo '# stub' > \"\$XDG_DATA_HOME/zinit/zinit.git/zinit.zsh\"
    source \"${MODULE}\"
    print \$HISTORY_SUBSTRING_SEARCH_HIGHLIGHT_FOUND
  "
  [[ "$output" == *"green"* ]]
}

@test "DIRENV_LOG_FORMAT suppressed when direnv available" {
  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    mkdir -p \"\$XDG_DATA_HOME/zinit/zinit.git\"
    echo '# stub' > \"\$XDG_DATA_HOME/zinit/zinit.git/zinit.zsh\"
    source \"${MODULE}\"
    [[ \"\$DIRENV_LOG_FORMAT\" == \"\" ]]
  "
  (( status == 0 ))
}

@test "direnv cache file created" {
  run_zsh_raw "
    export PATH=\"${BATS_TEST_DIRNAME}/mocks/zsh:/usr/bin:/bin\"
    mkdir -p \"\$XDG_DATA_HOME/zinit/zinit.git\"
    echo '# stub' > \"\$XDG_DATA_HOME/zinit/zinit.git/zinit.zsh\"
    source \"${MODULE}\"
    [[ -f \"\$XDG_CACHE_HOME/zsh/direnv-hook.zsh\" ]]
  "
  (( status == 0 ))
}
