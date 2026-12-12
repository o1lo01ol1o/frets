Place staged runtime resources here before building the iOS app:

- `ammann-beekner-geometry.json`
- `music21_corpus_catalog.json` (optional; large, recommended only for ad hoc or debug builds)

To include the optional catalog, run the following from the repository
root with `music21` installed, then regenerate the project with XcodeGen.

```sh
python3 scripts/music21_corpus_catalog.py build
cp build/music21_corpus_catalog.json ios-app/HarmonicAnalyzer/Resources/
(cd ios-app && xcodegen generate)
```
