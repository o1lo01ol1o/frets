#include "harmonic_bridge.h"

#include <HsFFI.h>
#include <Rts.h>
#include <stdlib.h>

#include "Data_HarmonicAnalysis_FFI_stub.h"

static int bridge_initialized = 0;

static char *forward_json(char *(*fn)(char *), const char *json_request) {
  if (json_request == NULL) {
    return NULL;
  }
  return fn((char *)json_request);
}

int harmonic_bridge_init(void) {
  if (bridge_initialized) {
    return 1;
  }

  int argc = 1;
  char *argv[] = { "harmonic-bridge", NULL };
  char **pargv = argv;
  RtsConfig config = defaultRtsConfig;
  config.rts_opts_enabled = RtsOptsAll;
  config.rts_opts = "-N2 -A16m -M256m";
  config.rts_hs_main = HS_BOOL_FALSE;

  hs_init_ghc(&argc, &pargv, config);
  bridge_initialized = 1;
  return 1;
}

void harmonic_bridge_shutdown(void) {
  if (!bridge_initialized) {
    return;
  }

  hs_exit();
  bridge_initialized = 0;
}

int harmonic_bridge_load_resources(const char *bundle_resource_path) {
  if (!bridge_initialized || bundle_resource_path == NULL) {
    return 0;
  }

  return (int)hs_load_resources((char *)bundle_resource_path);
}

char *harmonic_bridge_analyze(const char *json_request) {
  return forward_json(hs_analyze, json_request);
}

char *harmonic_bridge_voice_leading(const char *json_request) {
  return forward_json(hs_voice_leading, json_request);
}

char *harmonic_bridge_scale_notes(const char *json_request) {
  return forward_json(hs_scale_notes, json_request);
}

char *harmonic_bridge_fretboard_occurrences(const char *json_request) {
  return forward_json(hs_fretboard_occurrences, json_request);
}

char *harmonic_bridge_fretboard_chord_names(const char *json_request) {
  return forward_json(hs_fretboard_chord_names, json_request);
}

char *harmonic_bridge_fretboard_optimal_tuning(const char *json_request) {
  return forward_json(hs_fretboard_optimal_tuning, json_request);
}

char *harmonic_bridge_tonnetz_options(void) {
  return hs_tonnetz_options();
}

char *harmonic_bridge_tonnetz_tiling(const char *json_request) {
  return forward_json(hs_tonnetz_tiling, json_request);
}

char *harmonic_bridge_tonnetz_recording_render(const char *json_request) {
  return forward_json(hs_tonnetz_recording_render, json_request);
}

char *harmonic_bridge_musicxml_search(const char *json_request) {
  return forward_json(hs_musicxml_search, json_request);
}

char *harmonic_bridge_musicxml_lookup(const char *json_request) {
  return forward_json(hs_musicxml_lookup, json_request);
}

char *harmonic_bridge_musicxml_render(const char *json_request) {
  return forward_json(hs_musicxml_render, json_request);
}

void harmonic_bridge_free(char *ptr) {
  free(ptr);
}
