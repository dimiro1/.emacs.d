# Rebuild IosevkaMiro

To use the fonts as shipped, install the TTFs in [Normal](Normal/) or
[Extended](Extended/). Emacs uses Normal width at 15 pt.

The [saved build plan](private-build-plans.toml) uses Iosevka’s `ss08`
style. It builds Regular, SemiBold, Bold and ExtraBold in both widths,
each upright and italic.

## Build from source

The commands below use [Iosevka v34.9.2](https://github.com/be5invis/Iosevka/blob/v34.9.2/doc/custom-build.md).
For newer releases, check the [current upstream build guide](https://github.com/be5invis/Iosevka/blob/main/doc/custom-build.md)
for changes to dependencies and build options.

Install Git, Node.js 18 or later, npm and `ttfautohint`. Make sure each
command is on your `PATH`. From the root of this Emacs repository, run

```sh
build_dir=$(mktemp -d)
git clone --depth 1 --branch v34.9.2 https://github.com/be5invis/Iosevka.git "$build_dir/Iosevka"
cp fonts/IosevkaMiro/private-build-plans.toml "$build_dir/Iosevka/"
cd "$build_dir/Iosevka"
npm install
npm run build -- --jCmd=4 ttf::IosevkaMiro
```

Look in `dist/IosevkaMiro/TTF/` for 16 hinted fonts. If memory is tight,
reduce `--jCmd=4` to `--jCmd=1`. To update the bundled fonts, copy files
with `Extended` in their names into [Extended](Extended/) and the remaining
files into [Normal](Normal/). Keep the [license](LICENSE.md) with the fonts.
