import Combine
import Foundation
import CHarmonicBridge

@MainActor
final class HarmonicBridge: ObservableObject {
    @Published var analysisResult: AnalyzeResponse?
    @Published var voiceLeadingResult: JSONDictionary?
    @Published var scaleNotesResult: JSONDictionary?
    @Published var fretboardOccurrencesResult: JSONDictionary?
    @Published var fretboardChordNamesResult: JSONDictionary?
    @Published var optimalTuningResult: JSONDictionary?
    @Published var tonnetzOptions: JSONDictionary?
    @Published var tonnetzTilingResult: JSONDictionary?
    @Published var tonnetzRecordingRenderResult: JSONDictionary?
    @Published var musicXmlSearchResult: JSONDictionary?
    @Published var musicXmlLookupResult: JSONDictionary?
    @Published var musicXmlRenderResult: JSONDictionary?
    @Published var isInitialized = false
    @Published var lastError: String?

    private let queue = DispatchQueue(label: "com.arity.harmonic-bridge", qos: .userInitiated)
    private let encoder = JSONEncoder()
    private let decoder = JSONDecoder()

    init() {
        start()
    }

    func start() {
        queue.async { [weak self] in
            guard let self else { return }
            let initResult = harmonic_bridge_init()
            guard initResult != 0 else {
                self.publishError("Failed to initialize the Haskell RTS.")
                return
            }

            guard let resourcePath = Bundle.main.resourcePath else {
                self.publishError("Missing application resource path.")
                return
            }

            let loadResult = resourcePath.withCString { harmonic_bridge_load_resources($0) }
            guard loadResult != 0 else {
                self.publishError("Failed to load bundled Tonnetz geometry or catalog resources.")
                return
            }

            DispatchQueue.main.async {
                self.isInitialized = true
            }
        }
    }

    func analyze(request: AnalyzeRequest) {
        perform(request: request, endpoint: harmonic_bridge_analyze, as: AnalyzeResponse.self) { [weak self] response in
            self?.analysisResult = response
        }
    }

    func voiceLeading(request: VoiceLeadingRequest) {
        perform(request: request, endpoint: harmonic_bridge_voice_leading, as: JSONDictionary.self) { [weak self] response in
            self?.voiceLeadingResult = response
        }
    }

    func scaleNotes(request: ScaleNotesRequest) {
        perform(request: request, endpoint: harmonic_bridge_scale_notes, as: JSONDictionary.self) { [weak self] response in
            self?.scaleNotesResult = response
        }
    }

    func fretboardOccurrences(request: FretboardOccurrencesRequest) {
        perform(request: request, endpoint: harmonic_bridge_fretboard_occurrences, as: JSONDictionary.self) { [weak self] response in
            self?.fretboardOccurrencesResult = response
        }
    }

    func fretboardChordNames(request: FretboardChordNamesRequest) {
        perform(request: request, endpoint: harmonic_bridge_fretboard_chord_names, as: JSONDictionary.self) { [weak self] response in
            self?.fretboardChordNamesResult = response
        }
    }

    func optimalTuning(request: OptimalTuningRequest) {
        perform(request: request, endpoint: harmonic_bridge_fretboard_optimal_tuning, as: JSONDictionary.self) { [weak self] response in
            self?.optimalTuningResult = response
        }
    }

    func loadTonnetzOptions() {
        performNoRequest(endpoint: harmonic_bridge_tonnetz_options, as: JSONDictionary.self) { [weak self] response in
            self?.tonnetzOptions = response
        }
    }

    func tonnetzTiling(request: TonnetzTilingRequest) {
        perform(request: request, endpoint: harmonic_bridge_tonnetz_tiling, as: JSONDictionary.self) { [weak self] response in
            self?.tonnetzTilingResult = response
        }
    }

    func tonnetzRecordingRender(request: TonnetzRecordingRenderRequest) {
        perform(request: request, endpoint: harmonic_bridge_tonnetz_recording_render, as: JSONDictionary.self) { [weak self] response in
            self?.tonnetzRecordingRenderResult = response
        }
    }

    func musicXmlSearch(request: MusicXmlSearchRequest) {
        perform(request: request, endpoint: harmonic_bridge_musicxml_search, as: JSONDictionary.self) { [weak self] response in
            self?.musicXmlSearchResult = response
        }
    }

    func musicXmlLookup(request: MusicXmlLookupRequest) {
        perform(request: request, endpoint: harmonic_bridge_musicxml_lookup, as: JSONDictionary.self) { [weak self] response in
            self?.musicXmlLookupResult = response
        }
    }

    func musicXmlRender(request: MusicXmlRenderRequest) {
        perform(request: request, endpoint: harmonic_bridge_musicxml_render, as: JSONDictionary.self) { [weak self] response in
            self?.musicXmlRenderResult = response
        }
    }

    deinit {
        harmonic_bridge_shutdown()
    }

    private func perform<Request: Encodable, Response: Decodable>(
        request: Request,
        endpoint: @escaping (UnsafePointer<CChar>?) -> UnsafeMutablePointer<CChar>?,
        as responseType: Response.Type,
        assign: @escaping (Response) -> Void
    ) {
        queue.async { [weak self] in
            guard let self else { return }
            do {
                let payload = try self.encoder.encode(request)
                guard let jsonString = String(data: payload, encoding: .utf8) else {
                    self.publishError("Unable to encode request JSON.")
                    return
                }
                let response: Response = try jsonString.withCString { cString in
                    let pointer = endpoint(cString)
                    return try self.decodeResponse(pointer, as: responseType)
                }
                DispatchQueue.main.async {
                    assign(response)
                }
            } catch {
                self.publishError(error.localizedDescription)
            }
        }
    }

    private func performNoRequest<Response: Decodable>(
        endpoint: @escaping () -> UnsafeMutablePointer<CChar>?,
        as responseType: Response.Type,
        assign: @escaping (Response) -> Void
    ) {
        queue.async { [weak self] in
            guard let self else { return }
            do {
                let response = try self.decodeResponse(endpoint(), as: responseType)
                DispatchQueue.main.async {
                    assign(response)
                }
            } catch {
                self.publishError(error.localizedDescription)
            }
        }
    }

    private func decodeResponse<Response: Decodable>(
        _ pointer: UnsafeMutablePointer<CChar>?,
        as responseType: Response.Type
    ) throws -> Response {
        guard let pointer else {
            throw BridgeError.transport("Bridge returned a null pointer.")
        }
        defer {
            harmonic_bridge_free(pointer)
        }

        let json = String(cString: pointer)
        guard let data = json.data(using: .utf8) else {
            throw BridgeError.transport("Bridge returned non-UTF8 data.")
        }

        if let errorResponse = try? decoder.decode(BridgeErrorResponse.self, from: data) {
            throw BridgeError.remote(errorResponse.error)
        }

        return try decoder.decode(responseType, from: data)
    }

    private func publishError(_ message: String) {
        DispatchQueue.main.async {
            self.lastError = message
        }
    }
}

private enum BridgeError: LocalizedError {
    case transport(String)
    case remote(String)

    var errorDescription: String? {
        switch self {
        case .transport(let message):
            return message
        case .remote(let message):
            return message
        }
    }
}
