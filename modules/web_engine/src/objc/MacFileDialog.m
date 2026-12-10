// Copyright (c) 2026-present Allan CORNET (Nelson)
// SPDX-License-Identifier: LGPL-3.0-or-later
#import <Cocoa/Cocoa.h>
#include <stdlib.h>
#include <string.h>

// The file chooser of the system for the desktop page: mode is "open", "save" or
// "dir"; extensions are without their dot. Answers 1 when canceled, 2 with the
// chosen path in `selected` (to free).
__attribute__((visibility("default"))) int
nelson_mac_file_dialog(const char* mode, const char* title, const char* directory,
    const char* name, const char* const* extensions, int count, char** selected)
{
    __block int outcome = 1;
    __block char* result = NULL;
    void (^show)(void) = ^{
        @autoreleasepool {
            const BOOL save = strcmp(mode, "save") == 0;
            const BOOL folder = strcmp(mode, "dir") == 0;
            NSSavePanel* panel = nil;
            if (save) {
                panel = [NSSavePanel savePanel];
            } else {
                NSOpenPanel* open = [NSOpenPanel openPanel];
                [open setCanChooseFiles:!folder];
                [open setCanChooseDirectories:folder];
                [open setAllowsMultipleSelection:NO];
                panel = open;
            }
            if (title != NULL && title[0] != '\0') {
                NSString* text = [NSString stringWithUTF8String:title];
                [panel setTitle:text];
                [panel setMessage:text];
            }
            if (directory != NULL && directory[0] != '\0') {
                [panel setDirectoryURL:[NSURL fileURLWithPath:[NSString stringWithUTF8String:directory]
                                                  isDirectory:YES]];
            }
            if (save && name != NULL && name[0] != '\0') {
                [panel setNameFieldStringValue:[NSString stringWithUTF8String:name]];
            }
            if (!folder && count > 0) {
                NSMutableArray* types = [NSMutableArray arrayWithCapacity:(NSUInteger)count];
                for (int k = 0; k < count; ++k) {
                    [types addObject:[NSString stringWithUTF8String:extensions[k]]];
                }
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
                [panel setAllowedFileTypes:types];
#pragma clang diagnostic pop
                [panel setAllowsOtherFileTypes:YES];
            }
            if ([panel runModal] == NSModalResponseOK) {
                NSURL* url = [panel URL];
                if (url != nil) {
                    result = strdup([[url path] fileSystemRepresentation]);
                    outcome = 2;
                }
            }
        }
    };
    // AppKit runs on the main thread, which turns the application loop
    if ([NSThread isMainThread]) {
        show();
    } else {
        dispatch_sync(dispatch_get_main_queue(), show);
    }
    *selected = result;
    return outcome;
}
