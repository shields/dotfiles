// Copyright © 2026 Michael Shields
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

// LSSetDefaultRoleHandlerForContentType, which duti uses, returns success on
// macOS 27 for most types without changing their default.

import AppKit
import UniformTypeIdentifiers

func fail(_ message: String) -> Never {
  FileHandle.standardError.write(Data("default-app.swift: \(message)\n".utf8))
  exit(1)
}

let arguments = CommandLine.arguments.dropFirst()
guard let appPath = arguments.first, arguments.count > 1 else {
  fail("usage: default-app.swift APP EXTENSION...")
}
let app = URL(fileURLWithPath: appPath)
let status = LSRegisterURL(app as CFURL, true)
guard status == noErr else {
  fail("cannot register \(appPath) with Launch Services: \(status)")
}
for filenameExtension in arguments.dropFirst() {
  guard let type = UTType(filenameExtension: filenameExtension) else {
    fail("no type for .\(filenameExtension)")
  }
  // `try await setDefaultApplication(at:toOpen:)` resolves here to the
  // overload whose completion handler defaults to nil, so the script would
  // exit before Launch Services applies the change.
  let error: Error? = await withCheckedContinuation { continuation in
    NSWorkspace.shared.setDefaultApplication(at: app, toOpen: type) { error in
      continuation.resume(returning: error)
    }
  }
  if let error {
    fail("cannot open .\(filenameExtension) (\(type.identifier)) with \(appPath): \(error)")
  }
}
