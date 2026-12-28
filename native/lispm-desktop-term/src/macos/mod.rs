// macOS desktop utilities: AppKit / Core Animation ObjC runtime helpers,
// wristwatch busy pointer (`cursor'), and translucent glass windows (`glass').
//
// Copyright (C) 2026  Ryan.K
// SPDX-License-Identifier: AGPL-3.0-or-later
//
// Separated from the cross-platform terminal PTY emulator (`lib.rs', `pty.rs',
// `status.rs') so all macOS-specific ObjC method swizzling and AppKit FFI live
// behind one fallible, panic-free boundary.

#![cfg_attr(not(target_os = "macos"), allow(dead_code))]

pub mod cursor;
pub mod glass;

use std::fmt;

/// Returned when an ObjC class does not expose an expected instance method
/// for swizzling, allowing callers to surface an Emacs error or degrade
/// cleanly instead of panicking across the C ABI boundary.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SwizzleError {
    pub class: &'static str,
    pub selector: &'static str,
}

impl fmt::Display for SwizzleError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "ObjC class {} lacks instance method -{}",
            self.class, self.selector
        )
    }
}

impl std::error::Error for SwizzleError {}

#[cfg(target_os = "macos")]
pub(crate) mod objc {
    use emacs::{Env, Result};
    use objc2::rc::Retained;
    use objc2::runtime::{AnyClass, Imp, Method, Sel};
    use objc2::MainThreadMarker;
    use objc2_app_kit::NSApplication;

    use super::SwizzleError;

    /// Ensure the caller is running on Emacs's main thread, signalling an
    /// Emacs error with MESSAGE otherwise.
    pub(crate) fn main_thread(env: &Env, message: &str) -> Result<MainThreadMarker> {
        match MainThreadMarker::new() {
            Some(mtm) => Ok(mtm),
            None => env.signal(env.intern("error")?, (message,)),
        }
    }

    /// Emacs's application object, if there is one: a batch Emacs has none.
    pub(crate) fn application(_: MainThreadMarker) -> Option<Retained<NSApplication>> {
        extern "C" {
            static NSApp: *mut NSApplication;
        }
        // SAFETY: AppKit's own global, read on Emacs's thread.
        unsafe { Retained::retain(NSApp) }
    }

    /// Look up an instance method on CLASS without panicking.
    pub(crate) fn lookup_instance_method<'a>(
        class: &'a AnyClass,
        class_name: &'static str,
        selector: Sel,
        selector_name: &'static str,
    ) -> std::result::Result<&'a Method, SwizzleError> {
        class.instance_method(selector).ok_or(SwizzleError {
            class: class_name,
            selector: selector_name,
        })
    }

    /// Replace an instance method's implementation on CLASS, returning the
    /// previous implementation or `SwizzleError' if the selector is missing.
    ///
    /// # Safety
    /// REPLACEMENT must match the ObjC ABI signature of SELECTOR on CLASS.
    pub(crate) unsafe fn swizzle_instance_method(
        class: &AnyClass,
        class_name: &'static str,
        selector: Sel,
        selector_name: &'static str,
        replacement: Imp,
    ) -> std::result::Result<Imp, SwizzleError> {
        let method = lookup_instance_method(class, class_name, selector, selector_name)?;
        Ok(unsafe { method.set_implementation(replacement) })
    }
}

#[cfg(test)]
mod tests {
    use super::SwizzleError;

    #[test]
    fn swizzle_error_formats_class_and_selector() {
        let err = SwizzleError {
            class: "NSCursor",
            selector: "set",
        };
        assert_eq!(
            err.to_string(),
            "ObjC class NSCursor lacks instance method -set"
        );
    }

    #[cfg(target_os = "macos")]
    #[test]
    fn lookup_and_swizzle_missing_selector_return_error_without_panicking() {
        use objc2::runtime::{AnyObject, Imp, Sel};
        use objc2::{sel, ClassType};
        use objc2_app_kit::{NSCursor, NSWindow};

        use super::objc::{lookup_instance_method, swizzle_instance_method};

        unsafe extern "C-unwind" fn dummy(_: *mut AnyObject, _: Sel) {}

        let missing = sel!(lispmDesktopNonExistentSelectorForTest);
        assert_eq!(
            lookup_instance_method(
                NSCursor::class(),
                "NSCursor",
                missing,
                "lispmDesktopNonExistentSelectorForTest",
            )
            .unwrap_err(),
            SwizzleError {
                class: "NSCursor",
                selector: "lispmDesktopNonExistentSelectorForTest",
            }
        );

        let imp: Imp = unsafe {
            std::mem::transmute::<unsafe extern "C-unwind" fn(*mut AnyObject, Sel), Imp>(dummy)
        };
        let err = unsafe {
            swizzle_instance_method(
                NSWindow::class(),
                "NSWindow",
                missing,
                "lispmDesktopNonExistentSelectorForTest",
                imp,
            )
        }
        .unwrap_err();
        assert_eq!(
            err,
            SwizzleError {
                class: "NSWindow",
                selector: "lispmDesktopNonExistentSelectorForTest",
            }
        );
    }

    #[cfg(target_os = "macos")]
    #[test]
    fn expected_appkit_methods_exist() {
        use objc2::{sel, ClassType};
        use objc2_app_kit::{NSCursor, NSWindow};

        use super::objc::lookup_instance_method;

        assert!(lookup_instance_method(NSCursor::class(), "NSCursor", sel!(set), "set").is_ok());
        assert!(lookup_instance_method(
            NSWindow::class(),
            "NSWindow",
            sel!(setOpaque:),
            "setOpaque:",
        )
        .is_ok());
        assert!(lookup_instance_method(
            NSWindow::class(),
            "NSWindow",
            sel!(setBackgroundColor:),
            "setBackgroundColor:",
        )
        .is_ok());
    }
}
