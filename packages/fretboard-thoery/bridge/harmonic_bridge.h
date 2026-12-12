#pragma once

#ifdef __cplusplus
extern "C" {
#endif

int harmonic_bridge_init(void);
void harmonic_bridge_shutdown(void);
int harmonic_bridge_load_resources(const char *bundle_resource_path);

char *harmonic_bridge_analyze(const char *json_request);
char *harmonic_bridge_voice_leading(const char *json_request);
char *harmonic_bridge_scale_notes(const char *json_request);
char *harmonic_bridge_fretboard_occurrences(const char *json_request);
char *harmonic_bridge_fretboard_chord_names(const char *json_request);
char *harmonic_bridge_fretboard_optimal_tuning(const char *json_request);
char *harmonic_bridge_tonnetz_options(void);
char *harmonic_bridge_tonnetz_tiling(const char *json_request);
char *harmonic_bridge_tonnetz_recording_render(const char *json_request);
char *harmonic_bridge_musicxml_search(const char *json_request);
char *harmonic_bridge_musicxml_lookup(const char *json_request);
char *harmonic_bridge_musicxml_render(const char *json_request);

void harmonic_bridge_free(char *ptr);

#ifdef __cplusplus
}
#endif
