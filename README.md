# 2jump

Generate a two-hop Mihomo/Clash profile from one or more local YAML files. The generated `First-Jump` group selects the entry proxy, and `2-Jump` selects the exit proxy. Choose `DIRECT` in `First-Jump` to use the exit proxy in a single hop.

## Build

Use GHC 9.10.3 and Cabal. Run these commands from the project directory.

```sh
cabal update
cabal build exe:make-2jump-profile
cabal test
```

## Generate a profile

The base input needs a nonempty inline `proxies` list and a `proxy-groups` list. Additional input files only need a `proxies` list (and optional `dns` section). At least one named proxy must be eligible to copy. Proxies with a `dialer-proxy` field or a name ending in the configured suffix are skipped.

```sh
cabal run make-2jump-profile -- profile.yaml
```

This writes `profile-2jump.yaml` next to the input. Import the generated file into Mihomo, choose `2-Jump` or `First-Jump` in a routing group, then use `First-Jump` and `2-Jump` to select the hops. Output uses UTF-8. YAML comments are discarded, and formatting may change.

### Merge multiple configs

Pass two or more YAML files to combine their proxies into one two-hop profile where any node from any config can be selected for `First-Jump` or `2-Jump`:

```sh
cabal run make-2jump-profile -- base.yaml provider2.yaml provider3.yaml -o merged.yaml
```

When merging multiple configs:

- **Base profile**: Top-level settings, `proxy-groups`, and `rules` come from the first config.
- **Proxy labeling**: Every named proxy is prefixed with its source config filename stem (e.g., `[base] HK 01`, `[provider2] HK 01`) to avoid collisions and make source configs obvious in `First-Jump` and `2-Jump`. References in the base config's `proxy-groups` (and intra-config `dialer-proxy` references) are updated automatically. Colliding basenames across directories are disambiguated with `-2`, `-3`, etc.
- **Per-config node DNS**: Each config's proxy server domains (excluding IPv4/IPv6 literals) are mapped in `dns.proxy-server-nameserver-policy` to that config's `dns.proxy-server-nameserver` (falling back to `dns.nameserver`). The generator also merges `dns.default-nameserver` from all configs and ensures `dns.proxy-server-nameserver` is non-empty so Mihomo activates `proxy-server-nameserver-policy`.

By default, the generator adds `2-Jump` and `First-Jump` to the first eligible `select` group and to subsequent `select` groups whose names contain `ai`, ignoring case. Use `--all-select` to target every eligible `select` group, or `--groups` to target exact names. Quote names that contain spaces.

```sh
cabal run make-2jump-profile -- profile.yaml --groups "Proxy" "AI Services" -o chained.yaml
```

## Merge custom rules

Create a file such as `custom-rules.yaml` with a top-level `rules` list. Each entry is a complete Mihomo rule with its destination.

```yaml
rules:
  - DOMAIN-SUFFIX,example.org,2-Jump
  - DOMAIN,internal.example,DIRECT
```

```sh
cabal run make-2jump-profile -- profile.yaml --rules custom-rules.yaml -o chained.yaml
```

Repeat `--rules FILE` to merge more files. Custom rules keep their file and list order and go before the input rules, so they get evaluated first. Exact duplicates keep their first occurrence. Put any `MATCH` catch-all in the input profile. If you rename `2-Jump`, use the new group name in your custom rules.

## Command-line options

| Option                     | Use                                                                         |
| -------------------------- | --------------------------------------------------------------------------- |
| `-o FILE`, `--output FILE` | Write to the specified YAML path.                                           |
| `--first-jump-name NAME`   | Rename the entry group. Defaults to `First-Jump`.                           |
| `--second-jump-name NAME`  | Rename the exit group. Defaults to `2-Jump`.                                |
| `--suffix TEXT`            | Set the suffix for proxy copies. Defaults to `[2-Jump]`.                    |
| `--groups NAME...`         | Target one or more exact group names. Takes precedence over `--all-select`. |
| `--all-select`             | Target every eligible `select` group.                                       |
| `--no-2jump`               | Disable 2-jump generation and only merge configs and rules (`-merged` default output). |
| `--rules FILE`             | Prepend custom rules from a YAML file. Repeatable.                          |
| `-h`, `--help`             | Show usage and options.                                                     |

```sh
cabal run make-2jump-profile -- --help
```

If Mihomo is installed, you can validate the output with `mihomo -t -f chained.yaml`.
