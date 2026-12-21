# owen.cafe

Static site built with Hugo and deployed to Cloudflare Pages.

## Requirements

- Hugo `v0.172.4` exactly. A distro package may carry a different version, so check `hugo version` against the Cloudflare `HUGO_VERSION` value before building.

## Build

```bash
hugo
```

## Live reload

```bash
hugo server
```

## Hugo version and upgrades

The deployed Hugo version is set by the `HUGO_VERSION` variable on the Cloudflare Pages project `owen-cafe`. It is set separately for the Preview and Production deployment configs and both must hold the same value. The production config stayed at `v0.145.0` while the port to `0.172.4` was verified on the `dev` preview deployment. It moves to the new version only after that check passes.

To upgrade Hugo:

1. Set `HUGO_VERSION` to the new version in both the Preview and Production deployment configs. Use the form `vX.Y.Z` with no surrounding space.
2. Build locally with that exact Hugo version and fix every deprecation the build reports. Deprecations are the early warning for the next forced port.
3. Push to a preview branch and check the preview deployment before merging to `master`.
4. Update the `min` under `[module.hugoVersion]` in `config.toml` and `min_version` in `themes/owen.cafe/theme.toml` to the new version in the same change.

Never upgrade the local Hugo alone. The version in use is whichever one `HUGO_VERSION` names, and the templates are only supported at that version. `config.toml` enforces this with a minimum version so a drifted builder fails with a version error instead of a template error.

## Palette

- background: `#111111`
- panel/node fill: `#191724`
- primary accent: `#5577dd`
- edge/accent: `#cdbae7`
- green accent: `#3f8f6b`
- red accent: `#9a4f67`
- text: `#eeeeee`

## Lightbox

Images and figures use the same pure-CSS lightbox.

- the preview is a link to `#lightbox-...`
- the overlay has the matching `id`
- CSS uses `.lightbox:target` to show the overlay
- the backdrop and close button link to `#`, clearing the target

Shared lightbox markup lives in [layouts/partials/lightbox.html](layouts/partials/lightbox.html). The CSS is in [themes/owen.cafe/assets/css/main.css](themes/owen.cafe/assets/css/main.css).
