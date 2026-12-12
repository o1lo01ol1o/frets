# HarmonicAnalyzer iOS App

This directory contains the XcodeGen-based iOS scaffold for consuming the
`fretboard-ios` foreign library through `CHarmonicBridge`.

Expected generated artifacts:

- `HarmonicAnalyzer/lib/libfretboard_ios.a`
- `HarmonicAnalyzer/lib/libHSrts.a`
- `HarmonicAnalyzer/lib/libopenblas.a`
- `HarmonicAnalyzer/lib/libgmp.a`
- `HarmonicAnalyzer/lib/libffi.a`
- `HarmonicAnalyzer/include/HsFFI.h`
- `HarmonicAnalyzer/include/Rts.h`
- `HarmonicAnalyzer/include/rts/...`

Use `../scripts/build-ios.sh` to stage headers, resources, and project files
before opening the generated Xcode project.
