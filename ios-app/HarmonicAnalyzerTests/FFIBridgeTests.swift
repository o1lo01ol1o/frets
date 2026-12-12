import Foundation
import XCTest
import CHarmonicBridge

final class FFIBridgeTests: XCTestCase {
    override class func setUp() {
        super.setUp()

        XCTAssertNotEqual(harmonic_bridge_init(), 0, "Expected the Haskell RTS to initialize.")

        let bundle = Bundle(for: FFIBridgeTests.self)
        guard let resourcePath = bundle.resourcePath else {
            XCTFail("Expected a resource path for the test bundle.")
            return
        }

        let loadResult = resourcePath.withCString { harmonic_bridge_load_resources($0) }
        XCTAssertNotEqual(loadResult, 0, "Expected bridge resources to load from the test bundle.")
    }

    override class func tearDown() {
        harmonic_bridge_shutdown()
        super.tearDown()
    }

    func testAnalyzeReturnsExpectedShape() throws {
        let request = """
        {
          "preset": "ModalDiatonic",
          "progression": [
            ["D", "F", "A"],
            ["G", "B", "D"],
            ["C", "E", "G"]
          ]
        }
        """

        let json = try callJSON(endpoint: harmonic_bridge_analyze, request: request)
        XCTAssertEqual(json["preset"] as? String, "ModalDiatonic")

        let steps = try requireArray(json["steps"], key: "steps")
        XCTAssertEqual(steps.count, 3)

        let firstStep = try requireObject(steps[0], key: "steps[0]")
        XCTAssertEqual(firstStep["index"] as? Int, 0)
        XCTAssertFalse((firstStep["pitchClassNames"] as? [String] ?? []).isEmpty)
    }

    func testTonnetzOptionsReturnsStructures() throws {
        let json = try callJSON(endpoint: harmonic_bridge_tonnetz_options)
        let structures = try requireArray(json["structures"], key: "structures")
        XCTAssertGreaterThanOrEqual(structures.count, 4)

        let firstStructure = try requireObject(structures[0], key: "structures[0]")
        XCTAssertNotNil(firstStructure["id"] as? String)
        XCTAssertNotNil(firstStructure["label"] as? String)
    }

    func testTonnetzTilingUsesLoadedGeometry() throws {
        let request = """
        {
          "structure": "Classical",
          "interval": [0, 2, 4, 6],
          "degree": "1",
          "baseMidi": 60
        }
        """

        let json = try callJSON(endpoint: harmonic_bridge_tonnetz_tiling, request: request)
        XCTAssertEqual(json["structure"] as? String, "Classical")

        let vertices = try requireArray(json["vertices"], key: "vertices")
        let polygons = try requireArray(json["polygons"], key: "polygons")
        XCTAssertFalse(vertices.isEmpty)
        XCTAssertFalse(polygons.isEmpty)
    }

    func testAnalyzeReturnsStructuredErrorForInvalidRequest() throws {
        let request = #"{"progression":[]}"#
        let json = try callJSON(endpoint: harmonic_bridge_analyze, request: request)

        XCTAssertEqual(json["kind"] as? String, "bad-request")
        XCTAssertNotNil(json["error"] as? String)
    }

    private func callJSON(
        endpoint: (UnsafePointer<CChar>?) -> UnsafeMutablePointer<CChar>?,
        request: String
    ) throws -> [String: Any] {
        try request.withCString { pointer in
            let responsePointer = endpoint(pointer)
            return try decodeJSON(responsePointer)
        }
    }

    private func callJSON(
        endpoint: () -> UnsafeMutablePointer<CChar>?
    ) throws -> [String: Any] {
        try decodeJSON(endpoint())
    }

    private func decodeJSON(
        _ pointer: UnsafeMutablePointer<CChar>?
    ) throws -> [String: Any] {
        guard let pointer else {
            throw TestBridgeError.nullPointer
        }
        defer {
            harmonic_bridge_free(pointer)
        }

        let text = String(cString: pointer)
        let data = try XCTUnwrap(text.data(using: .utf8))
        let jsonObject = try JSONSerialization.jsonObject(with: data)
        return try requireObject(jsonObject, key: "root")
    }

    private func requireObject(
        _ value: Any?,
        key: String
    ) throws -> [String: Any] {
        guard let object = value as? [String: Any] else {
            throw TestBridgeError.typeMismatch(key)
        }
        return object
    }

    private func requireArray(
        _ value: Any?,
        key: String
    ) throws -> [Any] {
        guard let array = value as? [Any] else {
            throw TestBridgeError.typeMismatch(key)
        }
        return array
    }
}

private enum TestBridgeError: Error {
    case nullPointer
    case typeMismatch(String)
}
