# Research: Fix Yazi Theme on 26.x

## R1: `[help]` key mapping (old → 26.x schema)

**Decision**: `on = { fg = "#94e2d5" }` → `chord = { fg = "#94e2d5" }`; `run = { fg = "#f5c2e7" }` → `action = { fg = "#f5c2e7" }`; `hovered` unchanged; `footer` deleted (no 26.x counterpart — changelog says "remove `footer`"); `border` left unset (defaults).

**Rationale**: changelog v26.8.15 #4074 states the exact supersession (`on`→`chord`, `run` and `desc`→`action`, `footer` removed). Reusing each old key's color for its successor preserves the visual intent without inventing values.

**Alternatives considered**: inventing a `border` style — speculative, rejected (YAGNI).

## R2: Guarding against regression

**Decision**: new config-validation test asserting the vendored flavor's `[help]` section contains none of the removed keys (`on`, `run`, `desc`, `footer`) and parses as TOML.

**Rationale**: the pin stays at rev 9511cb0 until upstream adapts; the vendored patch must survive repo churn. A key-name test is version-aware (comment cites the changelog) and offline.

**Alternatives considered**: downloading the full schema in tests — network, forbidden; pinning schema JSON in-repo — heavy for one section.

## R3: Does `light = "catppuccin-mocha"` break anything?

**Decision**: no — schema allows exactly `dark`/`light` strings; assigning the same dark flavor to both is the documented way to keep one flavor across modes (docs example shows both keys with the same flavor).

**Rationale**: verified against the official docs snippet ("If you want to use the `bar.yazi` flavor in both dark and light modes: dark = \"bar\", light = \"bar\"").

## R4: Hook interaction

**Decision**: no setup.sh change. `_post_install_yazi` tolerates "already exists" (setup.sh:1102-1105) — `ya pkg add` skips the existing vendored directory, so the patched copy at `tool/yazi/flavors/` (dir-linked to `~/.config/yazi/flavors/`) remains authoritative.

**Rationale**: verified in setup-engine evidence (001 FR-013/005 FR-009) and the hook's tolerate-list.
