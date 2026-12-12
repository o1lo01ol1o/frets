import SwiftUI

struct ContentView: View {
    @StateObject private var bridge = HarmonicBridge()

    var body: some View {
        NavigationStack {
            ScrollView {
                VStack(alignment: .leading, spacing: 20) {
                    header
                    controls
                    resultSection
                }
                .padding(20)
            }
            .navigationTitle("Harmonic Analyzer")
        }
    }

    private var header: some View {
        VStack(alignment: .leading, spacing: 8) {
            Text("Haskell-powered harmonic analysis")
                .font(.title2.weight(.semibold))
            Text("The iOS target calls the same algebraic backend contracts as the existing server.")
                .foregroundStyle(.secondary)
            if let error = bridge.lastError {
                Text(error)
                    .foregroundStyle(.red)
                    .font(.footnote.monospaced())
            } else if !bridge.isInitialized {
                ProgressView("Loading bridge resources…")
            }
        }
    }

    private var controls: some View {
        HStack {
            Button("Analyze ii-V-I") {
                bridge.analyze(request: .demo)
            }
            .buttonStyle(.borderedProminent)

            Button("Load Tonnetz Options") {
                bridge.loadTonnetzOptions()
            }
            .buttonStyle(.bordered)
            .disabled(!bridge.isInitialized)
        }
    }

    @ViewBuilder
    private var resultSection: some View {
        if let analysis = bridge.analysisResult {
            VStack(alignment: .leading, spacing: 12) {
                Text("Analyze Response")
                    .font(.headline)
                Text(analysis.preset)
                    .font(.subheadline)
                    .foregroundStyle(.secondary)
                ForEach(Array(analysis.steps.enumerated()), id: \.offset) { _, step in
                    VStack(alignment: .leading, spacing: 4) {
                        Text("\(step.key) • \(step.mode) • \(step.function)")
                            .font(.subheadline.weight(.medium))
                        Text(step.pitchClassNames.joined(separator: ", "))
                            .font(.footnote.monospaced())
                            .foregroundStyle(.secondary)
                    }
                    .frame(maxWidth: .infinity, alignment: .leading)
                    .padding(12)
                    .background(.thinMaterial, in: RoundedRectangle(cornerRadius: 12))
                }
            }
        } else if let tonnetz = bridge.tonnetzOptions {
            let structureCount = tonnetz["structures"]?.arrayValue?.count ?? 0
            VStack(alignment: .leading, spacing: 12) {
                Text("Tonnetz Options")
                    .font(.headline)
                Text("Loaded \(structureCount) structures.")
                    .font(.footnote)
                    .foregroundStyle(.secondary)
            }
        }
    }
}
