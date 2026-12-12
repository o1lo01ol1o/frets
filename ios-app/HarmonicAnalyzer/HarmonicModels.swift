import Foundation

struct AnalyzeRequest: Codable, Equatable {
    let preset: String?
    let progression: [[PitchClassValue]]

    static let demo = AnalyzeRequest(
        preset: "ModalDiatonic",
        progression: [
            [.name("D"), .name("F"), .name("A")],
            [.name("G"), .name("B"), .name("D")],
            [.name("C"), .name("E"), .name("G")]
        ]
    )
}

enum PitchClassValue: Codable, Equatable {
    case name(String)
    case number(Int)

    init(from decoder: Decoder) throws {
        let container = try decoder.singleValueContainer()
        if let stringValue = try? container.decode(String.self) {
            self = .name(stringValue)
        } else {
            self = .number(try container.decode(Int.self))
        }
    }

    func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        switch self {
        case .name(let value):
            try container.encode(value)
        case .number(let value):
            try container.encode(value)
        }
    }
}

struct AnalyzeResponse: Codable, Equatable {
    let preset: String
    let steps: [HarmonicStepResponse]
}

struct HarmonicStepResponse: Codable, Equatable {
    let index: Int
    let tonality: Int
    let key: String
    let weight: Double
    let pitchClasses: [Int]
    let pitchClassNames: [String]
    let scalePitchClasses: [Int]
    let scalePitchClassNames: [String]
    let scaleDegreeLabels: [String]
    let scaleDeviationPitchClasses: [Int]
    let scaleDeviationPitchClassNames: [String]
    let mode: String
    let function: String
    let degree: String
    let romanNumeral: String?
}

struct BridgeErrorResponse: Codable, Equatable {
    let error: String
    let kind: String?
}

enum JSONValue: Codable, Equatable {
    case string(String)
    case number(Double)
    case object([String: JSONValue])
    case array([JSONValue])
    case bool(Bool)
    case null

    init(from decoder: Decoder) throws {
        let container = try decoder.singleValueContainer()
        if let stringValue = try? container.decode(String.self) {
            self = .string(stringValue)
        } else if let numberValue = try? container.decode(Double.self) {
            self = .number(numberValue)
        } else if let boolValue = try? container.decode(Bool.self) {
            self = .bool(boolValue)
        } else if let objectValue = try? container.decode([String: JSONValue].self) {
            self = .object(objectValue)
        } else if let arrayValue = try? container.decode([JSONValue].self) {
            self = .array(arrayValue)
        } else if container.decodeNil() {
            self = .null
        } else {
            throw DecodingError.typeMismatch(JSONValue.self, .init(codingPath: decoder.codingPath, debugDescription: "Unsupported JSON value"))
        }
    }

    func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        switch self {
        case .string(let value):
            try container.encode(value)
        case .number(let value):
            try container.encode(value)
        case .object(let value):
            try container.encode(value)
        case .array(let value):
            try container.encode(value)
        case .bool(let value):
            try container.encode(value)
        case .null:
            try container.encodeNil()
        }
    }

    var arrayValue: [JSONValue]? {
        if case .array(let value) = self {
            return value
        }
        return nil
    }
}

typealias JSONDictionary = [String: JSONValue]
typealias VoiceLeadingRequest = JSONDictionary
typealias VoiceLeadingResponse = JSONDictionary
typealias ScaleNotesRequest = JSONDictionary
typealias ScaleNotesResponse = JSONDictionary
typealias FretboardOccurrencesRequest = JSONDictionary
typealias FretboardOccurrencesResponse = JSONDictionary
typealias FretboardChordNamesRequest = JSONDictionary
typealias FretboardChordNamesResponse = JSONDictionary
typealias OptimalTuningRequest = JSONDictionary
typealias OptimalTuningResponse = JSONDictionary
typealias TonnetzOptionsResponse = JSONDictionary
typealias TonnetzTilingRequest = JSONDictionary
typealias TonnetzTilingResponse = JSONDictionary
typealias TonnetzRecordingRenderRequest = JSONDictionary
typealias TonnetzRecordingRenderResponse = JSONDictionary
typealias MusicXmlSearchRequest = JSONDictionary
typealias MusicXmlSearchResponse = JSONDictionary
typealias MusicXmlLookupRequest = JSONDictionary
typealias MusicXmlLookupResponse = JSONDictionary
typealias MusicXmlRenderRequest = JSONDictionary
typealias MusicXmlRenderResponse = JSONDictionary
