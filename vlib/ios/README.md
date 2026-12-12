## Description

`ios` provides small UIKit bindings for iOS applications written in V: starting
the application run loop, creating colors, and working with table-view index
paths. It is implemented in `ios.c.v` and only builds for iOS targets.

## API

| Function | Purpose |
| --- | --- |
| `application_main(argc, argv, delegate_class_name)` | Starts the UIKit run loop with the given `UIApplicationDelegate` class. |
| `color(hex)` | Creates a `UIColor` from a `0xRRGGBB` value. |
| `color_alpha(hex, alpha)` | Creates a `UIColor` from a `0xRRGGBB` value and an alpha in `0.0..1.0`. |
| `index_path(row, section)` | Creates an `NSIndexPath` for a table-view row. |
| `index_path_row(index_path)` | Reads the row back from an `NSIndexPath`. |

Call `application_main` from your `main` function with the process argument
count and vector, and the name of an Objective-C class that adopts
`UIApplicationDelegate`; UIKit then drives the application through that
delegate. The other helpers wrap common UIKit/Foundation objects and can be
used from delegate callbacks. Since the module links against UIKit, examples
can only be built on an iOS target.
