import Foundation

#if !arch(arm64)
#error("unsupported platform")
#endif

public struct NoiseBoot {
  public static let petiteURL = Bundle.module.url(forResource: "boot/arm64-macos/petite", withExtension: "boot")!
  public static let schemeURL = Bundle.module.url(forResource: "boot/arm64-macos/scheme", withExtension: "boot")!
  public static let racketURL = Bundle.module.url(forResource: "boot/arm64-macos/racket", withExtension: "boot")!
}
