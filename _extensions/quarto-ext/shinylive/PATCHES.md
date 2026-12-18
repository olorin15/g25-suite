# Local Patches

This extension has been patched for compatibility with Quarto 1.11+.

## Changes from upstream v0.2.0

### 1. Class name matching (shinylive.lua lines ~415, ~452)

**Upstream:** Checked for `{shinylive-r}` (with braces) in code block classes.
**Patched:** Checks for `shinylive-r` (without braces).

**Reason:** Quarto 1.11 treats ```` ```{shinylive-r} ```` as an executable
Jupyter engine and fails with "No kernel found" before filters run.
Using ```` ```{.shinylive-r} ```` (dot prefix = CSS class) bypasses engine
detection, but the class name in the AST is `shinylive-r` without braces.

### 2. Removed `el.attributes.engine` setting (shinylive.lua lines ~452-459)

**Upstream:** Set `el.attributes.engine = "r"` after processing.
**Patched:** Removed — prevents Quarto 1.11 from attempting re-execution.

### 3. Defensive `quarto` global access (shinylive.lua line ~398)

**Upstream:** `if quarto.config ~= nil ...` (crashes if `quarto` is nil).
**Patched:** `if quarto ~= nil and quarto.config ~= nil ...`

## Required document syntax

Use dot-prefix class syntax in `.qmd` files:

````markdown
```{.shinylive-r}
#| standalone: true
# app code here
```
````

NOT the upstream syntax:

````markdown
```{shinylive-r}  <!-- This triggers Jupyter engine detection in Quarto 1.11 -->
```
````

## Required YAML

```yaml
format:
  html:
    embed-resources: false  # Required by shinylive
```

And per-document (or project-level):
```yaml
filters:
  - shinylive
```
