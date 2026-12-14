/* SPDX-FileCopyrightText: 2026 Edward Kmett
 * SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0 */
#import <Cocoa/Cocoa.h>
#include "accessibility.h"
#include "window.h"
#include <math.h>

static BOOL integer(id value, double maximum) {
    if (![value isKindOfClass:NSNumber.class] || CFGetTypeID((__bridge CFTypeRef)value)==CFBooleanGetTypeID()) return NO;
    double n=[value doubleValue]; return isfinite(n) && n>=0 && n<=maximum && floor(n)==n;
}
static BOOL boolean(id value) { return [value isKindOfClass:NSNumber.class] && CFGetTypeID((__bridge CFTypeRef)value)==CFBooleanGetTypeID(); }
static BOOL text(id value, NSUInteger limit, BOOL nonempty) {
    if (![value isKindOfClass:NSString.class]) return NO;
    NSUInteger count=0;
    for (NSUInteger i=0;i<[value length];++i) {
        unichar c=[value characterAtIndex:i];
        if (!c) return NO;
        if (CFStringIsSurrogateHighCharacter(c)) {
            if (++i==[value length] || !CFStringIsSurrogateLowCharacter([value characterAtIndex:i])) return NO;
        } else if (CFStringIsSurrogateLowCharacter(c)) return NO;
        if (++count>limit) return NO;
    }
    return !nonempty || count>0;
}
static BOOL identity(id value) {
    if (![value isKindOfClass:NSArray.class]) return NO;
    NSArray *parts=value;
    if (parts.count==1) return [parts[0] isEqual:@"sidebar"];
    if (parts.count!=3 || ![parts[0] isEqual:@"tree"] || !text(parts[1],48,YES) || [parts[1] length]!=48 || !text(parts[2],128,YES)) return NO;
    return [parts[1] rangeOfCharacterFromSet:[[NSCharacterSet characterSetWithCharactersInString:@"0123456789abcdef"] invertedSet]].location==NSNotFound;
}
static BOOL nullableBoolean(id value) { return value==NSNull.null || boolean(value); }
static NSInteger rowIndex(NSDictionary *node) { return node[@"index"]==NSNull.null ? NSNotFound : [node[@"index"] integerValue]; }
static BOOL bounds(id value, NSInteger cols, NSInteger rows) {
    if (value==NSNull.null) return YES;
    if (![value isKindOfClass:NSArray.class] || [value count]!=4) return NO;
    NSArray *r=value;
    return integer(r[0],cols) && integer(r[1],rows) && integer(r[2],cols) && integer(r[3],rows) &&
           [r[2] integerValue]>0 && [r[3] integerValue]>0 && [r[0] integerValue]+[r[2] integerValue]<=cols && [r[1] integerValue]+[r[3] integerValue]<=rows;
}

@class HideAXHost;
@interface HideAXRow : NSAccessibilityElement <NSAccessibilityRow>
@property(weak) HideAXHost *host;
@property(weak) HideAXRow *discloser;
@property(copy) NSDictionary *record;
@property(copy) NSArray<HideAXRow *> *disclosedRows;
- (void)retire;
@end
@interface HideAXHost : NSView <NSAccessibilityOutline>
@property(copy) NSDictionary *record;
@property(copy) NSArray<HideAXRow *> *rows;
@property(copy) NSDictionary<NSArray *,HideAXRow *> *nodes;
@end
static HideAXHost *host;
static NSRect screenFrame(NSView *view, id value) {
    if (!view.window || value==NSNull.null || !value) return NSZeroRect;
    NSArray *r=value; double rectangle[4];
    if (!thc_accessibility_cell_rect([r[0] intValue],[r[1] intValue],[r[2] intValue],[r[3] intValue],rectangle)) return NSZeroRect;
    NSRect frame=NSMakeRect(rectangle[0],rectangle[1],rectangle[2],rectangle[3]);
    if (!view.isFlipped) frame.origin.y=NSHeight(view.bounds)-NSMaxY(frame);
    return NSAccessibilityFrameInView(view,frame);
}
static BOOL readOnlySelector(SEL selector) {
    NSString *name=NSStringFromSelector(selector);
    return ![name hasPrefix:@"setAccessibility"] && ![name hasPrefix:@"accessibilityPerform"];
}
@implementation HideAXRow
- (BOOL)isAccessibilityElement { return self.record!=nil; }
- (NSAccessibilityRole)accessibilityRole { return NSAccessibilityRowRole; }
- (NSString *)accessibilityLabel { return self.record[@"name"]; }
- (id)accessibilityParent { return self.host; }
- (NSRect)accessibilityFrame { return screenFrame(self.host,self.record[@"bounds"]); }
- (NSInteger)accessibilityIndex { return rowIndex(self.record); }
- (NSInteger)accessibilityDisclosureLevel { return [self.record[@"level"] integerValue]-1; }
- (BOOL)isAccessibilitySelected { return [self.record[@"selected"] boolValue]; }
- (BOOL)isAccessibilityDisclosed { return self.record[@"expanded"]!=NSNull.null && [self.record[@"expanded"] boolValue]; }
- (id)accessibilityDisclosedByRow { return self.discloser; }
- (id)accessibilityDisclosedRows { return self.disclosedRows; }
- (BOOL)isAccessibilityFocused { return NO; }
- (NSString *)accessibilityHelp {
    NSMutableArray *parts=[NSMutableArray new];
    if ([self.record[@"focused"] boolValue]) [parts addObject:@"Focused in editor"];
    if ([self.record[@"loading"] boolValue]) [parts addObject:@"Loading children"];
    if ([self.record[@"moreChildren"] boolValue]) [parts addObject:@"Children are not fully loaded"];
    return [parts componentsJoinedByString:@". "];
}
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector {
    return readOnlySelector(selector) && !(selector==@selector(accessibilityIndex) && self.record[@"index"]==NSNull.null) && [super isAccessibilitySelectorAllowed:selector];
}
- (void)retire { self.record=nil; self.disclosedRows=nil; self.discloser=nil; self.host=nil; }
@end
@implementation HideAXHost
- (BOOL)isFlipped { return YES; }
- (BOOL)acceptsFirstResponder { return NO; }
- (NSView *)hitTest:(NSPoint)point { (void)point; return nil; }
- (BOOL)isAccessibilityElement { return self.rows.count>0; }
- (NSAccessibilityRole)accessibilityRole { return NSAccessibilityOutlineRole; }
- (NSString *)accessibilityLabel { return self.record[@"name"]; }
- (NSString *)accessibilityHelp { return @"Read-only visible sidebar; use editor controls to open or change files."; }
- (NSRect)accessibilityFrame { return screenFrame(self,self.record[@"bounds"]); }
- (NSArray *)accessibilityChildren { return self.rows; }
- (NSArray *)accessibilityRows { return self.rows; }
- (NSArray *)accessibilityVisibleRows {
    NSMutableArray *visible=[NSMutableArray new]; for (HideAXRow *row in self.rows) if (row.record[@"bounds"]!=NSNull.null) [visible addObject:row]; return visible;
}
- (NSArray *)accessibilitySelectedRows {
    NSMutableArray *selected=[NSMutableArray new]; for (HideAXRow *row in self.rows) if (row.isAccessibilitySelected) [selected addObject:row]; return selected;
}
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector { return readOnlySelector(selector) && [super isAccessibilitySelectorAllowed:selector]; }
@end

/* Images expose only four closed viewport actions. Copied controls identify an
 * exact current image view; no pixels, source edits or executable commands enter
 * the accessibility adapter. AX focus never changes SDL's first responder. */
@class HideAXCanvas;
@interface HideAXImage : NSAccessibilityElement
@property(weak) HideAXCanvas *host;
@property(copy) NSDictionary *record;
@property(copy) NSArray<NSAccessibilityCustomAction *> *actions;
@property(strong) NSObject *actionLifetime;
@property BOOL focused;
- (BOOL)current;
- (void)updateRecord:(NSDictionary *)record;
- (void)retire;
@end
@interface HideAXCanvas : NSView
@property(copy) NSArray<HideAXImage *> *images;
@property(copy) NSDictionary<NSNumber *,HideAXImage *> *nodes;
@end
static HideAXCanvas *canvasHost;
static BOOL dialogPresent;
static BOOL menuPresent;
static void clearMenuAccessibility(void);
static NSDictionary *imageControls(NSDictionary *record) {
    id value=record[@"controls"];return [value isKindOfClass:NSDictionary.class] ? value : nil;
}
static BOOL decimalIdentity(id value) {
    if (!text(value,20,YES) || [value characterAtIndex:0]=='0') return NO;
    for (NSUInteger i=0;i<[value length];++i) {
        unichar c=[value characterAtIndex:i];if (c<'0' || c>'9') return NO;
    }
    return YES;
}
static BOOL imageControlsValid(NSDictionary *record,NSInteger cols,NSInteger rows) {
    id value=record[@"controls"];
    if (!value || value==NSNull.null) return YES;
    if (![value isKindOfClass:NSDictionary.class] || [value count]!=4) return NO;
    NSDictionary *controls=value;id resource=controls[@"resource"],anchor=controls[@"anchor"];
    if (!integer(controls[@"id"],2147483647) || ![controls[@"id"] isEqual:record[@"id"]] ||
        !decimalIdentity(controls[@"view"]) || !text(resource,48,YES) || [resource length]!=48 ||
        [resource rangeOfCharacterFromSet:[[NSCharacterSet characterSetWithCharactersInString:@"0123456789abcdef"] invertedSet]].location!=NSNotFound ||
        ![anchor isKindOfClass:NSArray.class] || [anchor count]!=2 || !integer(anchor[0],cols-1) || !integer(anchor[1],rows-1)) return NO;
    NSArray *rectangle=record[@"bounds"];
    NSInteger x=[anchor[0] integerValue],y=[anchor[1] integerValue];
    return x>=[rectangle[0] integerValue] && x<[rectangle[0] integerValue]+[rectangle[2] integerValue] &&
           y>=[rectangle[1] integerValue] && y<[rectangle[1] integerValue]+[rectangle[3] integerValue];
}
@implementation HideAXImage
- (BOOL)current {
    return NSThread.isMainThread && self.record && self.host==canvasHost && self.host.window &&
        !self.host.isHiddenOrHasHiddenAncestor && !dialogPresent && self.host.nodes[self.record[@"id"]]==self;
}
- (BOOL)isAccessibilityElement { return self.record!=nil; }
- (NSAccessibilityRole)accessibilityRole { return NSAccessibilityImageRole; }
- (NSString *)accessibilityLabel { return self.record[@"name"]; }
- (NSString *)accessibilityHelp { return self.record[@"description"]; }
- (id)accessibilityParent { return self.host; }
- (NSRect)accessibilityFrame { return screenFrame(self.host,self.record[@"bounds"]); }
- (BOOL)isAccessibilityFocused { return self.focused && [self current]; }
- (void)setAccessibilityFocused:(BOOL)focused {
    if (![self current] || !self.actionLifetime) return;
    for (HideAXImage *image in self.host.images) image.focused=focused && image==self;
    if (focused) NSAccessibilityPostNotification(self,NSAccessibilityFocusedUIElementChangedNotification);
}
- (NSArray<NSAccessibilityCustomAction *> *)accessibilityCustomActions { return [self current] ? self.actions : nil; }
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector {
    if (selector==@selector(setAccessibilityFocused:)) return [self current] && self.actionLifetime && [super isAccessibilitySelectorAllowed:selector];
    return readOnlySelector(selector) && [super isAccessibilitySelectorAllowed:selector];
}
- (void)updateRecord:(NSDictionary *)record {
    NSDictionary *previous=imageControls(self.record),*controls=imageControls(record);
    self.record=record;
    if (self.actionLifetime && [previous isEqual:controls]) return;
    self.actions=nil;self.actionLifetime=nil;
    if (!controls) { self.focused=NO;return; }
    NSObject *lifetime=[NSObject new];self.actionLifetime=lifetime;
    NSDictionary *target=[controls copy];__weak HideAXImage *weakImage=self;
    NSArray *labels=@[@"Fit Image",@"Actual Size",@"Zoom In",@"Zoom Out"];
    NSArray *names=@[@"fit",@"actual-size",@"zoom-in",@"zoom-out"];
    NSMutableArray *actions=[NSMutableArray new];
    for (NSUInteger i=0;i<names.count;++i) {
        NSString *name=names[i];
        [actions addObject:[[NSAccessibilityCustomAction alloc] initWithName:labels[i] handler:^BOOL {
            HideAXImage *image=weakImage;
            if (![image current] || image.actionLifetime!=lifetime || ![imageControls(image.record) isEqual:target]) return NO;
            NSData *json=[NSJSONSerialization dataWithJSONObject:@{@"type":@"canvas-action",@"target":target,@"action":name} options:0 error:nil];
            return json && json.length<=1024 && thc_post_canvas_action(json.bytes,json.length);
        }]];
    }
    self.actions=actions;
}
- (void)retire { self.record=nil;self.actions=nil;self.actionLifetime=nil;self.focused=NO;self.host=nil; }
@end
@implementation HideAXCanvas
- (BOOL)isFlipped { return YES; }
- (BOOL)acceptsFirstResponder { return NO; }
- (NSView *)hitTest:(NSPoint)point { (void)point; return nil; }
- (BOOL)isAccessibilityElement { return self.images.count>0; }
- (NSAccessibilityRole)accessibilityRole { return NSAccessibilityGroupRole; }
- (NSString *)accessibilityLabel { return @"Images"; }
- (NSArray *)accessibilityChildren { return self.images; }
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector { return readOnlySelector(selector) && [super isAccessibilitySelectorAllowed:selector]; }
@end
static void clearCanvasAccessibility(void) {
    NSView *parent=canvasHost.superview;
    for (HideAXImage *image in canvasHost.images) [image retire];
    canvasHost.images=nil; canvasHost.nodes=nil; [canvasHost removeFromSuperview]; canvasHost=nil;
    if (parent) NSAccessibilityPostNotification(parent,NSAccessibilityLayoutChangedNotification);
}
static int updateCanvasAccessibility(void *native_window,NSDictionary *snapshot) {
    NSArray *size=snapshot[@"size"],*values=snapshot[@"images"];
    if (![size isKindOfClass:NSArray.class] || size.count!=2 || !integer(size[0],512) || !integer(size[1],256) ||
        [size[0] integerValue]<1 || [size[1] integerValue]<1 || ![values isKindOfClass:NSArray.class] || values.count>64) goto invalid;
    @autoreleasepool {
        NSMutableSet *identities=[NSMutableSet new];
        for (NSDictionary *entry in values) {
            if (![entry isKindOfClass:NSDictionary.class] || !integer(entry[@"id"],2147483647) || ![entry[@"id"] integerValue] ||
                !text(entry[@"name"],256,NO) || !text(entry[@"description"],1024,NO) || entry[@"bounds"]==NSNull.null ||
                !bounds(entry[@"bounds"],[size[0] integerValue],[size[1] integerValue]) || !imageControlsValid(entry,[size[0] integerValue],[size[1] integerValue]) ||
                [identities containsObject:entry[@"id"]]) goto invalid;
            [identities addObject:entry[@"id"]];
        }
        if (!values.count) { clearCanvasAccessibility(); return 1; }
        NSWindow *window=(__bridge NSWindow *)native_window;
        if (canvasHost && canvasHost.window!=window) clearCanvasAccessibility();
        if (!canvasHost) {
            canvasHost=[[HideAXCanvas alloc] initWithFrame:window.contentView.bounds];
            canvasHost.autoresizingMask=NSViewWidthSizable|NSViewHeightSizable;
            [window.contentView addSubview:canvasHost];
        }
        NSMutableDictionary *nodes=[NSMutableDictionary new]; NSMutableArray *images=[NSMutableArray new];
        for (NSDictionary *entry in values) {
            HideAXImage *image=canvasHost.nodes[entry[@"id"]];
            NSDictionary *previous=imageControls(image.record),*next=imageControls(entry);
            if (previous && next && ![previous[@"resource"] isEqual:next[@"resource"]]) { [image retire];image=nil; }
            if (!image) image=[HideAXImage new];
            [image updateRecord:entry];image.host=canvasHost;nodes[entry[@"id"]]=image;[images addObject:image];
        }
        for (NSNumber *ident in canvasHost.nodes) if (!nodes[ident]) [canvasHost.nodes[ident] retire];
        canvasHost.nodes=nodes;canvasHost.images=images;
        NSAccessibilityPostNotification(canvasHost,NSAccessibilityLayoutChangedNotification);
        return 1;
    }
invalid:
    clearCanvasAccessibility(); return 0;
}

/* A copied visible excerpt. Static text supplies no text-range, editing or
 * focus interface, and never reads source buffers or hidden editor state. */
@interface HideAXSource : NSView
@property(copy) NSDictionary *record;
@end
static HideAXSource *sourceHost;
static BOOL sourceIdentity(id value) {
    if (![value isKindOfClass:NSArray.class] || [value count]!=3 || ![value[0] isEqual:@"source"]) return NO;
    for (NSUInteger i=1;i<3;++i) {
        id part=value[i];
        if (!text(part,20,YES) || ([part length]>1 && [part characterAtIndex:0]=='0')) return NO;
        for (NSUInteger j=0;j<[part length];++j) {
            unichar c=[part characterAtIndex:j];if (c<'0' || c>'9') return NO;
        }
    }
    return YES;
}
static BOOL sourceText(id value,NSUInteger limit,BOOL multiline,NSUInteger *lines) {
    if (!text(value,limit,NO)) return NO;
    NSUInteger count=1,column=0;
    for (NSUInteger i=0;i<[value length];++i) {
        unichar c=[value characterAtIndex:i];
        if (multiline && c=='\n') { ++count;column=0; }
        else {
            if (c<32 || (c>=127 && c<=159)) return NO;
            if (multiline && !CFStringIsSurrogateLowCharacter(c) && ++column>2048) return NO;
        }
    }
    if (lines) *lines=count;
    return YES;
}
static NSString *selectedHelpLink(NSDictionary *source) {
    id selected=source[@"help"][@"selectedLink"];
    return selected==NSNull.null ? nil : selected;
}
@implementation HideAXSource
- (BOOL)isFlipped { return YES; }
- (BOOL)acceptsFirstResponder { return NO; }
- (NSView *)hitTest:(NSPoint)point { (void)point;return nil; }
- (BOOL)isAccessibilityElement { return self.record!=nil; }
- (NSAccessibilityRole)accessibilityRole { return NSAccessibilityStaticTextRole; }
- (NSString *)accessibilityRoleDescription {
    return self.record[@"help"] ? @"Help text" : [super accessibilityRoleDescription];
}
- (NSString *)accessibilityLabel { return self.record[@"name"]; }
- (id)accessibilityValue { return self.record[@"value"]; }
- (id)accessibilityParent { return self.record ? self.superview : nil; }
- (NSRect)accessibilityFrame { return screenFrame(self,self.record[@"bounds"]); }
- (NSArray *)accessibilityChildren { return self.record ? @[] : nil; }
- (BOOL)isAccessibilityFocused { return NO; }
- (NSString *)accessibilityHelp {
    if (!self.record) return nil;
    NSString *excerpt=self.record[@"help"] ? @"Help" : @"source";
    NSString *selected=selectedHelpLink(self.record);
    return [NSString stringWithFormat:@"Read-only visible %@ excerpt, line %@, display column %@.%@%@",
        excerpt,self.record[@"firstLine"],self.record[@"firstColumn"],
        [self.record[@"truncated"] boolValue] ? @" Some visible content is omitted." : @"",
        selected ? [NSString stringWithFormat:@" Selected link: %@.",selected] : @""];
}
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector {
    if (!self.record) return NO;
    // A StaticText role must not inherit NSView's optional text-range API.
    return (selector==@selector(isAccessibilityElement) || selector==@selector(accessibilityRole) ||
        selector==@selector(accessibilityRoleDescription) || selector==@selector(accessibilityLabel) ||
        selector==@selector(accessibilityValue) || selector==@selector(accessibilityHelp) ||
        selector==@selector(accessibilityParent) || selector==@selector(accessibilityFrame) ||
        selector==@selector(accessibilityChildren) || selector==@selector(isAccessibilityFocused)) &&
        [super isAccessibilitySelectorAllowed:selector];
}
@end
static void clearSourceAccessibility(void) {
    NSView *parent=sourceHost.superview;
    sourceHost.record=nil;[sourceHost removeFromSuperview];sourceHost=nil;
    if (parent) NSAccessibilityPostNotification(parent,NSAccessibilityLayoutChangedNotification);
}
static int updateSourceAccessibility(void *native_window,NSDictionary *wrapper,size_t length) {
    NSArray *size=wrapper[@"size"];NSDictionary *snapshot=wrapper[@"source"];
    id help=nil;
    if (length>262144 || ![size isKindOfClass:NSArray.class] || size.count!=2 || !integer(size[0],512) || !integer(size[1],256) ||
        [size[0] integerValue]<1 || [size[1] integerValue]<1 || ![snapshot isKindOfClass:NSDictionary.class] ||
        !boolean(snapshot[@"present"]) || !boolean(snapshot[@"readOnly"]) || ![snapshot[@"readOnly"] boolValue]) goto invalid;
    help=snapshot[@"help"];
    if (help) {
        if (![snapshot[@"present"] boolValue] || ![help isKindOfClass:NSDictionary.class] || [help count]!=1) goto invalid;
        id label=help[@"selectedLink"];
        if (label!=NSNull.null && (!sourceText(label,256,NO,NULL) || [label length]==0)) goto invalid;
    }
    if (![snapshot[@"present"] boolValue]) { clearSourceAccessibility();return 1; }
    @autoreleasepool {
        NSUInteger lines=0;
        if (!sourceIdentity(snapshot[@"id"]) || !integer(snapshot[@"revision"],9007199254740991) || !sourceText(snapshot[@"name"],256,NO,NULL) ||
            snapshot[@"bounds"]==NSNull.null || !bounds(snapshot[@"bounds"],[size[0] integerValue],[size[1] integerValue]) ||
            !integer(snapshot[@"firstLine"],9007199254740991) || [snapshot[@"firstLine"] integerValue]<1 ||
            !integer(snapshot[@"firstColumn"],9007199254740991) || !integer(snapshot[@"lineCount"],256) || [snapshot[@"lineCount"] integerValue]<1 ||
            [snapshot[@"lineCount"] integerValue]>[snapshot[@"bounds"][3] integerValue] ||
            [snapshot[@"firstLine"] unsignedLongLongValue]>9007199254740991ULL-[snapshot[@"lineCount"] unsignedLongLongValue]+1 ||
            !sourceText(snapshot[@"value"],32768,YES,&lines) || lines!=[snapshot[@"lineCount"] unsignedIntegerValue] || !boolean(snapshot[@"truncated"])) goto invalid;
        NSWindow *window=(__bridge NSWindow *)native_window;
        if (sourceHost && (sourceHost.window!=window || ![sourceHost.record[@"id"] isEqual:snapshot[@"id"]])) clearSourceAccessibility();
        if (!sourceHost) {
            sourceHost=[[HideAXSource alloc] initWithFrame:window.contentView.bounds];
            sourceHost.autoresizingMask=NSViewWidthSizable|NSViewHeightSizable;[window.contentView addSubview:sourceHost];
        }
        NSDictionary *previous=sourceHost.record;
        if ([previous isEqual:snapshot]) return 1;
        sourceHost.record=snapshot;
        if (previous[@"help"] && help && [previous[@"revision"] isEqual:snapshot[@"revision"]]) {
            NSString *selected=selectedHelpLink(snapshot),*formerlySelected=selectedHelpLink(previous);
            if (selected && ![selected isEqual:formerlySelected]) {
                NSString *announcement=[NSString stringWithFormat:@"Selected link: %@",selected];
                NSAccessibilityPostNotificationWithUserInfo(NSApp,NSAccessibilityAnnouncementRequestedNotification,
                    @{NSAccessibilityAnnouncementKey:announcement,NSAccessibilityPriorityKey:@(NSAccessibilityPriorityMedium)});
            }
            // Selection changes alone leave the accessible excerpt and its geometry intact.
            NSMutableDictionary *oldExcerpt=[previous mutableCopy];
            oldExcerpt[@"help"]=help;
            if ([oldExcerpt isEqual:snapshot]) return 1;
        }
        NSAccessibilityPostNotification(sourceHost,NSAccessibilityLayoutChangedNotification);return 1;
    }
invalid:
    clearSourceAccessibility();return 0;
}

static void clearSidebarAccessibility(void) {
    NSView *parent=host.superview;
    for (HideAXRow *row in host.rows) [row retire];
    host.rows=nil; host.nodes=nil; host.record=nil;
    [host removeFromSuperview]; host=nil;
    if (parent) NSAccessibilityPostNotification(parent,NSAccessibilityLayoutChangedNotification);
}
/* A complete current-modal snapshot. Structural IDs preserve reading location
 * only; neither values nor visibility introduce actions or OS input focus. */
@class HideAXDialog;
@interface HideAXControl : NSAccessibilityElement
@property(weak) HideAXDialog *host;
@property(weak) id parent;
@property(copy) NSDictionary *record;
@property(copy) NSArray<HideAXControl *> *children;
- (void)retire;
@end
@interface HideAXDialog : NSView
@property(copy) NSDictionary *record;
@property(copy) NSArray<HideAXControl *> *children;
@property(copy) NSDictionary<NSArray *,HideAXControl *> *nodes;
@property BOOL truncated;
@property BOOL hapticFeedback;
- (void)crossedButton:(NSTrackingArea *)area dragging:(BOOL)dragging;
- (void)requestHapticFeedback;
@end
static HideAXDialog *dialogHost;
static NSArray *dialogRoles(void) { return @[@"dialog",@"text",@"textbox",@"checkbox",@"radiogroup",@"radio",@"listbox",@"option",@"combobox",@"button"]; }
static BOOL dialogIdentity(id value) {
    if (![value isKindOfClass:NSArray.class] || ![value count] || [value count]>5 || ![value[0] isEqual:@"dialog"]) return NO;
    for (NSString *part in value) {
        if (!text(part,24,YES)) return NO;
        if ([@[@"dialog",@"field",@"body",@"button",@"option"] containsObject:part]) continue;
        if ([part rangeOfCharacterFromSet:[[NSCharacterSet characterSetWithCharactersInString:@"0123456789"] invertedSet]].location!=NSNotFound) return NO;
    }
    return YES;
}
static NSUInteger scalarCount(NSString *value) {
    NSUInteger count=value.length;
    for (NSUInteger i=0;i<value.length;++i) if (CFStringIsSurrogateLowCharacter([value characterAtIndex:i])) --count;
    return count;
}
static NSString *dialogHelp(NSDictionary *record) {
    return [record[@"focused"] boolValue] ? @"Read-only snapshot. Focused in editor." : @"Read-only snapshot; use editor controls to change this dialog.";
}
@implementation HideAXControl
- (BOOL)isAccessibilityElement { return self.record!=nil; }
- (NSAccessibilityRole)accessibilityRole {
    NSString *role=self.record[@"role"];
    if ([role isEqual:@"text"]) return NSAccessibilityStaticTextRole;
    if ([role isEqual:@"textbox"]) return [self.record[@"multiline"] boolValue] ? NSAccessibilityTextAreaRole : NSAccessibilityTextFieldRole;
    if ([role isEqual:@"checkbox"]) return NSAccessibilityCheckBoxRole;
    if ([role isEqual:@"radio"]) return NSAccessibilityRadioButtonRole;
    if ([role isEqual:@"radiogroup"]) return NSAccessibilityRadioGroupRole;
    if ([role isEqual:@"listbox"]) return NSAccessibilityListRole;
    if ([role isEqual:@"option"]) return NSAccessibilityRowRole;
    if ([role isEqual:@"combobox"]) return NSAccessibilityComboBoxRole;
    return NSAccessibilityButtonRole;
}
- (NSString *)accessibilityLabel { return self.record[@"name"]; }
- (id)accessibilityValue {
    NSString *role=self.record[@"role"];
    id value=[role isEqual:@"checkbox"] || [role isEqual:@"radio"] ? self.record[@"checked"] : self.record[@"value"];
    return value==NSNull.null ? nil : value;
}
- (id)accessibilityParent { return self.parent; }
- (NSArray *)accessibilityChildren { return self.children; }
- (NSArray *)accessibilitySelectedChildren {
    NSMutableArray *selected=[NSMutableArray new];
    for (HideAXControl *child in self.children) if (child.record[@"selected"]!=NSNull.null && [child.record[@"selected"] boolValue]) [selected addObject:child];
    return selected;
}
- (NSRect)accessibilityFrame { return screenFrame(self.host,self.record[@"bounds"]); }
- (BOOL)isAccessibilitySelected { return self.record[@"selected"]!=NSNull.null && [self.record[@"selected"] boolValue]; }
- (BOOL)isAccessibilityExpanded { return self.record[@"expanded"]!=NSNull.null && [self.record[@"expanded"] boolValue]; }
- (BOOL)isAccessibilityFocused { return NO; }
- (NSString *)accessibilityHelp { return self.record ? dialogHelp(self.record) : nil; }
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector {
    if ((selector==@selector(accessibilityValue) && !self.accessibilityValue) ||
        (selector==@selector(isAccessibilitySelected) && self.record[@"selected"]==NSNull.null) ||
        (selector==@selector(isAccessibilityExpanded) && self.record[@"expanded"]==NSNull.null)) return NO;
    return readOnlySelector(selector) && [super isAccessibilitySelectorAllowed:selector];
}
- (void)retire { self.record=nil;self.children=nil;self.parent=nil;self.host=nil; }
@end
@implementation HideAXDialog
- (void)updateTrackingAreas {
    [super updateTrackingAreas];
    NSArray<NSTrackingArea *> *previous=self.trackingAreas.copy;
    NSMutableArray<NSTrackingArea *> *retained=[NSMutableArray new];
    if (self.hapticFeedback) for (HideAXControl *control in self.nodes.allValues) {
        if (![control.record[@"role"] isEqual:@"button"]) continue;
        NSArray *r=control.record[@"bounds"]; double rect[4];
        if (!thc_accessibility_cell_rect([r[0] intValue],[r[1] intValue],[r[2] intValue],[r[3] intValue],rect)) continue;
        NSRect frame=NSMakeRect(rect[0],rect[1],rect[2],rect[3]);
        NSTrackingArea *area=nil;
        for (NSTrackingArea *candidate in previous)
            if ([candidate.userInfo[@"id"] isEqual:control.record[@"id"]] && NSEqualRects(candidate.rect,frame)) { area=candidate;break; }
        if (!area) {
            area=[[NSTrackingArea alloc] initWithRect:frame options:NSTrackingMouseEnteredAndExited|NSTrackingActiveInKeyWindow
                owner:self userInfo:@{@"id":control.record[@"id"]}];
            [self addTrackingArea:area];
        }
        [retained addObject:area];
    }
    // Editing a field or repainting must not recreate the edge beneath a stationary pointer.
    for (NSTrackingArea *area in previous) if (![retained containsObject:area]) {
        [self removeTrackingArea:area];
    }
}
- (void)requestHapticFeedback {
    [NSHapticFeedbackManager.defaultPerformer performFeedbackPattern:NSHapticFeedbackPatternGeneric performanceTime:NSHapticFeedbackPerformanceTimeNow];
}
- (void)crossedButton:(NSTrackingArea *)area dragging:(BOOL)dragging {
    if (self.hapticFeedback && !dragging && area && [self.trackingAreas containsObject:area]) [self requestHapticFeedback];
}
// AppKit owns edge state, including areas created beneath a stationary pointer.
- (void)mouseEntered:(NSEvent *)event { [self crossedButton:event.trackingArea dragging:NSEvent.pressedMouseButtons!=0]; }
- (void)mouseExited:(NSEvent *)event { [self crossedButton:event.trackingArea dragging:NSEvent.pressedMouseButtons!=0]; }
- (BOOL)isFlipped { return YES; }
- (BOOL)acceptsFirstResponder { return NO; }
- (NSView *)hitTest:(NSPoint)point { (void)point;return nil; }
- (BOOL)isAccessibilityElement { return self.record!=nil; }
- (NSAccessibilityRole)accessibilityRole { return NSAccessibilityGroupRole; }
- (NSAccessibilitySubrole)accessibilitySubrole { return NSAccessibilityDialogSubrole; }
- (NSString *)accessibilityLabel { return self.record[@"name"]; }
- (NSString *)accessibilityHelp { return self.truncated ? @"Read-only dialog snapshot. Some visible content is omitted." : @"Read-only dialog snapshot; use editor controls to change this dialog."; }
- (NSRect)accessibilityFrame { return screenFrame(self,self.record[@"bounds"]); }
- (NSArray *)accessibilityChildren { return self.children; }
- (BOOL)isAccessibilityFocused { return NO; }
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector { return readOnlySelector(selector) && [super isAccessibilitySelectorAllowed:selector]; }
@end
static void clearDialogAccessibility(void) {
    NSView *parent=dialogHost.superview;
    for (HideAXControl *control in dialogHost.nodes.allValues) [control retire];
    dialogHost.hapticFeedback=NO;[dialogHost updateTrackingAreas];
    dialogHost.children=nil;dialogHost.nodes=nil;dialogHost.record=nil;
    [dialogHost removeFromSuperview];dialogHost=nil;
    if (parent) NSAccessibilityPostNotification(parent,NSAccessibilityLayoutChangedNotification);
}
static int updateDialogAccessibility(void *native_window,NSDictionary *wrapper) {
    NSArray *size=wrapper[@"size"];NSDictionary *snapshot=wrapper[@"dialog"];
    id haptics=wrapper[@"hapticFeedback"] ?: @NO;
    if (!boolean(haptics)) goto invalid;
    if (![size isKindOfClass:NSArray.class] || size.count!=2 || !integer(size[0],512) || !integer(size[1],256) ||
        [size[0] integerValue]<1 || [size[1] integerValue]<1 || ![snapshot isKindOfClass:NSDictionary.class] ||
        !boolean(snapshot[@"present"]) || !boolean(snapshot[@"readOnly"]) || ![snapshot[@"readOnly"] boolValue] || !boolean(snapshot[@"truncated"])) goto invalid;
    @autoreleasepool {
        NSArray *values=snapshot[@"nodes"];
        if (![values isKindOfClass:NSArray.class] || values.count>256 || (![snapshot[@"present"] boolValue] && values.count)) goto invalid;
        NSMutableDictionary<NSArray *,NSDictionary *> *records=[NSMutableDictionary new];NSDictionary *root=nil;NSUInteger budget=0;
        for (NSDictionary *node in values) {
            if (![node isKindOfClass:NSDictionary.class] || !dialogIdentity(node[@"id"]) || ![dialogRoles() containsObject:node[@"role"]] ||
                !text(node[@"name"],256,NO) || !(node[@"value"]==NSNull.null || text(node[@"value"],2048,NO)) || node[@"bounds"]==NSNull.null ||
                !bounds(node[@"bounds"],[size[0] integerValue],[size[1] integerValue]) || !boolean(node[@"focused"]) || !boolean(node[@"multiline"]) ||
                !nullableBoolean(node[@"checked"]) || !nullableBoolean(node[@"selected"]) || !nullableBoolean(node[@"expanded"]) || records[node[@"id"]]) goto invalid;
            budget+=scalarCount(node[@"name"])+(node[@"value"]==NSNull.null ? 0 : scalarCount(node[@"value"]));if (budget>32768) goto invalid;
            records[node[@"id"]]=node;
            if ([node[@"id"] isEqual:@[@"dialog"]] && [node[@"role"] isEqual:@"dialog"] && node[@"parent"]==NSNull.null) root=node;
            else if ([node[@"role"] isEqual:@"dialog"] || !dialogIdentity(node[@"parent"])) goto invalid;
        }
        if (values.count && !root) goto invalid;
        for (NSDictionary *node in values) if (node!=root) {
            NSDictionary *parent=records[node[@"parent"]];NSUInteger depth=0;
            while (parent && parent!=root && depth<5) { ++depth;parent=records[parent[@"parent"]]; }
            if (parent!=root) goto invalid;
        }
        dialogPresent=[snapshot[@"present"] boolValue];
        if (dialogPresent) { clearMenuAccessibility();menuPresent=NO;clearSidebarAccessibility();clearCanvasAccessibility();clearSourceAccessibility(); }
        if (!values.count) { clearDialogAccessibility();return 1; }
        NSWindow *window=(__bridge NSWindow *)native_window;
        if (dialogHost && dialogHost.window!=window) clearDialogAccessibility();
        if (!dialogHost) {
            dialogHost=[[HideAXDialog alloc] initWithFrame:window.contentView.bounds];
            dialogHost.autoresizingMask=NSViewWidthSizable|NSViewHeightSizable;[window.contentView addSubview:dialogHost];
        }
        BOOL changed=dialogHost.hapticFeedback!=[haptics boolValue] || ![root isEqual:dialogHost.record] || dialogHost.truncated!=[snapshot[@"truncated"] boolValue] || dialogHost.nodes.count!=values.count-1;
        for (NSDictionary *node in values) if (node!=root && ![node isEqual:dialogHost.nodes[node[@"id"]].record]) changed=YES;
        if (!changed) return 1;
        NSMutableDictionary *nodes=[NSMutableDictionary new],*children=[NSMutableDictionary new];
        for (NSDictionary *node in values) if (node!=root) {
            NSArray *key=node[@"id"];HideAXControl *control=dialogHost.nodes[key] ?: [HideAXControl new];
            control.record=node;control.host=dialogHost;nodes[key]=control;
            NSArray *parent=node[@"parent"];if (!children[parent]) children[parent]=[NSMutableArray new];[children[parent] addObject:control];
        }
        for (NSArray *key in nodes) {
            HideAXControl *control=nodes[key];control.parent=[control.record[@"parent"] isEqual:root[@"id"]] ? dialogHost : nodes[control.record[@"parent"]];
            control.children=children[key] ?: @[];
        }
        for (NSArray *key in dialogHost.nodes) if (!nodes[key]) [dialogHost.nodes[key] retire];
        dialogHost.record=root;dialogHost.nodes=nodes;dialogHost.children=children[root[@"id"]] ?: @[];dialogHost.truncated=[snapshot[@"truncated"] boolValue];
        dialogHost.hapticFeedback=[haptics boolValue];[dialogHost updateTrackingAreas];
        NSAccessibilityPostNotification(dialogHost,NSAccessibilityLayoutChangedNotification);return 1;
    }
invalid:
    clearDialogAccessibility();clearMenuAccessibility();menuPresent=NO;clearSidebarAccessibility();clearCanvasAccessibility();clearSourceAccessibility();dialogPresent=YES;return 0;
}

/* Only the painted dropdown is represented here. Real NSMenus keep their own
 * AppKit accessibility. These objects have no action, focus or mutation route. */
@class HideAXMenu;
@interface HideAXMenuItem : NSAccessibilityElement
@property(weak) HideAXMenu *host;
@property(copy) NSDictionary *record;
- (void)retire;
@end
@interface HideAXMenu : NSView
@property(copy) NSDictionary *record;
@property(copy) NSArray<HideAXMenuItem *> *items;
@property(copy) NSDictionary<NSArray *,HideAXMenuItem *> *nodes;
@property BOOL truncated;
@end
static HideAXMenu *menuHost;
@implementation HideAXMenuItem
- (BOOL)isAccessibilityElement { return self.record!=nil; }
- (NSAccessibilityRole)accessibilityRole { return NSAccessibilityMenuItemRole; }
- (NSString *)accessibilityLabel { return self.record[@"name"]; }
- (id)accessibilityParent { return self.host; }
- (NSRect)accessibilityFrame { return screenFrame(self.host,self.record[@"bounds"]); }
- (BOOL)isAccessibilityEnabled { return [self.record[@"enabled"] boolValue]; }
- (BOOL)isAccessibilitySelected { return [self.record[@"current"] boolValue]; }
- (BOOL)isAccessibilityFocused { return NO; }
- (id)accessibilityValue { id value=self.record[@"checked"];return value==NSNull.null ? nil : value; }
- (NSString *)accessibilityHelp {
    if (!self.record) return nil;
    NSMutableArray *parts=[NSMutableArray arrayWithObject:@"Read-only menu item; use editor controls to activate."];
    if ([self.record[@"current"] boolValue]) [parts addObject:@"Current in editor."];
    if (self.record[@"checked"]!=NSNull.null) [parts addObject:[self.record[@"checked"] boolValue] ? @"Checked default buffer view." : @"Unchecked default buffer view."];
    if ([self.record[@"shortcut"] length]) [parts addObject:[@"Shortcut: " stringByAppendingString:self.record[@"shortcut"]]];
    return [parts componentsJoinedByString:@" "];
}
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector { return readOnlySelector(selector) && [super isAccessibilitySelectorAllowed:selector]; }
/* AppKit has no modern property for the standard AXMenuItemMarkChar attribute.
 * Publish that read-only menu trait as well as its bounded spoken description. */
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
- (NSArray *)accessibilityAttributeNames {
    NSArray *names=[super accessibilityAttributeNames] ?: @[];
    return self.record && self.record[@"checked"]!=NSNull.null ? [names arrayByAddingObject:@"AXMenuItemMarkChar"] : names;
}
- (id)accessibilityAttributeValue:(NSString *)attribute {
    if ([attribute isEqual:@"AXMenuItemMarkChar"]) return self.record && self.record[@"checked"]!=NSNull.null ? ([self.record[@"checked"] boolValue] ? @"●" : @"") : nil;
    return [super accessibilityAttributeValue:attribute];
}
- (BOOL)accessibilityIsAttributeSettable:(NSString *)attribute { (void)attribute;return NO; }
- (NSArray *)accessibilityActionNames { return @[]; }
- (void)accessibilityPerformAction:(NSString *)action { (void)action; }
#pragma clang diagnostic pop
- (void)retire { self.record=nil;self.host=nil; }
@end
@implementation HideAXMenu
- (BOOL)isFlipped { return YES; }
- (BOOL)acceptsFirstResponder { return NO; }
- (NSView *)hitTest:(NSPoint)point { (void)point;return nil; }
- (BOOL)isAccessibilityElement { return self.record!=nil; }
- (NSAccessibilityRole)accessibilityRole { return NSAccessibilityMenuRole; }
- (NSString *)accessibilityLabel { return self.record[@"name"]; }
- (NSString *)accessibilityHelp { return self.truncated ? @"Read-only open menu. Some menu items are not included." : @"Read-only open menu; use editor controls to activate items."; }
- (NSRect)accessibilityFrame { return screenFrame(self,self.record[@"bounds"]); }
- (NSArray *)accessibilityChildren { return self.items; }
- (NSArray *)accessibilitySelectedChildren {
    NSMutableArray *selected=[NSMutableArray new];for (HideAXMenuItem *item in self.items) if (item.isAccessibilitySelected) [selected addObject:item];return selected;
}
- (BOOL)isAccessibilityFocused { return NO; }
- (BOOL)isAccessibilitySelectorAllowed:(SEL)selector { return readOnlySelector(selector) && [super isAccessibilitySelectorAllowed:selector]; }
@end
static void clearMenuAccessibility(void) {
    NSView *parent=menuHost.superview;
    for (HideAXMenuItem *item in menuHost.nodes.allValues) [item retire];
    menuHost.items=nil;menuHost.nodes=nil;menuHost.record=nil;[menuHost removeFromSuperview];menuHost=nil;
    if (parent) NSAccessibilityPostNotification(parent,NSAccessibilityLayoutChangedNotification);
}
static BOOL menuText(id value,NSUInteger limit) {
    if (!text(value,limit,NO)) return NO;
    for (NSUInteger i=0;i<[value length];++i) { unichar c=[value characterAtIndex:i];if (c<32 || (c>=127 && c<=159)) return NO; }
    return YES;
}
static BOOL menuOrdinal(id value) {
    return text(value,3,YES) && ([value isEqual:@"0"] || ![value hasPrefix:@"0"]) &&
        [value rangeOfCharacterFromSet:[[NSCharacterSet characterSetWithCharactersInString:@"0123456789"] invertedSet]].location==NSNotFound;
}
static BOOL menuIdentity(id value) {
    if (![value isKindOfClass:NSArray.class] || [value count]<2 || [value count]>6 || ![value[0] isEqual:@"menu"] ||
        ![@[@"file",@"edit",@"search",@"run",@"compile",@"debug",@"tools",@"options",@"window",@"help"] containsObject:value[1]]) return NO;
    if ([value count]==2) return YES;
    if (!menuOrdinal([value lastObject])) return NO;
    if ([value count]==4) return [value[2] isEqual:@"separator"];
    if ([value count]==5) return [value[2] isEqual:@"builtin"] && text(value[3],128,YES) &&
        [value[3] rangeOfCharacterFromSet:[[NSCharacterSet characterSetWithCharactersInString:@"abcdefghijklmnopqrstuvwxyz0123456789.-"] invertedSet]].location==NSNotFound;
    return [value count]==6 && [value[2] isEqual:@"contribution"] && text(value[3],48,YES) && [value[3] length]==48 &&
        [value[3] rangeOfCharacterFromSet:[[NSCharacterSet characterSetWithCharactersInString:@"0123456789abcdef"] invertedSet]].location==NSNotFound && text(value[4],20,YES) && ![value[4] hasPrefix:@"0"] &&
        [value[4] rangeOfCharacterFromSet:[[NSCharacterSet characterSetWithCharactersInString:@"0123456789"] invertedSet]].location==NSNotFound;
}
static int updateMenuAccessibility(void *native_window,NSDictionary *wrapper,size_t length) {
    NSArray *size=wrapper[@"size"];NSDictionary *snapshot=wrapper[@"menu"];
    if (length>262144 || ![size isKindOfClass:NSArray.class] || size.count!=2 || !integer(size[0],512) || !integer(size[1],256) ||
        [size[0] integerValue]<1 || [size[1] integerValue]<1 || ![snapshot isKindOfClass:NSDictionary.class] ||
        !boolean(snapshot[@"present"]) || !boolean(snapshot[@"readOnly"]) || ![snapshot[@"readOnly"] boolValue] || !boolean(snapshot[@"truncated"])) goto invalid;
    @autoreleasepool {
        NSArray *values=snapshot[@"nodes"];if (![values isKindOfClass:NSArray.class] || values.count>256 || (![snapshot[@"present"] boolValue] && values.count)) goto invalid;
        NSMutableDictionary *records=[NSMutableDictionary new];NSDictionary *root=nil;NSUInteger budget=0,current=0;
        for (NSDictionary *node in values) {
            if (![node isKindOfClass:NSDictionary.class] || !menuIdentity(node[@"id"]) ||
                ![@[@"menu",@"menuitem",@"menuitemradio",@"separator"] containsObject:node[@"role"]] ||
                !menuText(node[@"name"],256) || !menuText(node[@"shortcut"],64) || !boolean(node[@"current"]) || !boolean(node[@"enabled"]) ||
                !nullableBoolean(node[@"checked"]) || ([node[@"role"] isEqual:@"menuitemradio"]!=(node[@"checked"]!=NSNull.null)) ||
                node[@"bounds"]==NSNull.null || !bounds(node[@"bounds"],[size[0] integerValue],[size[1] integerValue]) || records[node[@"id"]]) goto invalid;
            budget+=scalarCount(node[@"name"])+scalarCount(node[@"shortcut"]);current+=[node[@"current"] boolValue];if (budget>32768 || current>1) goto invalid;
            records[node[@"id"]]=node;
            if ([node[@"role"] isEqual:@"menu"]) {
                if (root || [node[@"id"] count]!=2 || node[@"parent"]!=NSNull.null || [node[@"current"] boolValue] || ![node[@"enabled"] boolValue]) goto invalid;
                root=node;
            } else if ([node[@"id"] count]<=2 || [node[@"role"] isEqual:@"separator"]!=[node[@"id"][2] isEqual:@"separator"] || ([node[@"role"] isEqual:@"separator"] && ([node[@"current"] boolValue] || [node[@"enabled"] boolValue]))) goto invalid;
        }
        if (values.count && !root) goto invalid;
        for (NSDictionary *node in values) if (node!=root) {
            NSArray *r=root[@"bounds"],*b=node[@"bounds"];
            if (!menuIdentity(node[@"parent"]) || ![node[@"parent"] isEqual:root[@"id"]] || ![node[@"id"][1] isEqual:root[@"id"][1]] || [node[@"id"] count]<=2 ||
                [b[3] integerValue]!=1 || [b[0] integerValue]<[r[0] integerValue] || [b[1] integerValue]<[r[1] integerValue] ||
                [b[0] integerValue]+[b[2] integerValue]>[r[0] integerValue]+[r[2] integerValue] || [b[1] integerValue]+1>[r[1] integerValue]+[r[3] integerValue]) goto invalid;
        }
        menuPresent=[snapshot[@"present"] boolValue];
        if (menuPresent) { clearSidebarAccessibility();clearCanvasAccessibility();clearSourceAccessibility(); }
        if (!values.count) { clearMenuAccessibility();return 1; }
        NSWindow *window=(__bridge NSWindow *)native_window;
        if (menuHost && (menuHost.window!=window || ![menuHost.record[@"id"] isEqual:root[@"id"]])) clearMenuAccessibility();
        if (!menuHost) { menuHost=[[HideAXMenu alloc] initWithFrame:window.contentView.bounds];menuHost.autoresizingMask=NSViewWidthSizable|NSViewHeightSizable;[window.contentView addSubview:menuHost]; }
        BOOL changed=![menuHost.record isEqual:root] || menuHost.truncated!=[snapshot[@"truncated"] boolValue];
        NSMutableDictionary *nodes=[NSMutableDictionary new];NSMutableArray *items=[NSMutableArray new];
        for (NSDictionary *node in values) if (node!=root && ![node[@"role"] isEqual:@"separator"]) {
            HideAXMenuItem *item=menuHost.nodes[node[@"id"]] ?: [HideAXMenuItem new];if (![item.record isEqual:node]) changed=YES;
            item.record=node;item.host=menuHost;nodes[node[@"id"]]=item;[items addObject:item];
        }
        if (nodes.count!=menuHost.nodes.count) changed=YES;
        for (NSArray *key in menuHost.nodes) if (!nodes[key]) [menuHost.nodes[key] retire];
        menuHost.record=root;menuHost.nodes=nodes;menuHost.items=items;menuHost.truncated=[snapshot[@"truncated"] boolValue];
        if (changed) NSAccessibilityPostNotification(menuHost,NSAccessibilityLayoutChangedNotification);return 1;
    }
invalid:
    clearMenuAccessibility();clearSidebarAccessibility();clearCanvasAccessibility();clearSourceAccessibility();menuPresent=YES;return 0;
}
void thc_accessibility_close(void) {
    clearDialogAccessibility();dialogPresent=NO;clearMenuAccessibility();menuPresent=NO;clearCanvasAccessibility();clearSidebarAccessibility();clearSourceAccessibility();
}
void thc_accessibility_geometry_changed(void) {
    if (host.rows.count) NSAccessibilityPostNotification(host,NSAccessibilityLayoutChangedNotification);
    if (canvasHost.images.count) NSAccessibilityPostNotification(canvasHost,NSAccessibilityLayoutChangedNotification);
    if (sourceHost.record) NSAccessibilityPostNotification(sourceHost,NSAccessibilityLayoutChangedNotification);
    if (dialogHost.record) { [dialogHost updateTrackingAreas];NSAccessibilityPostNotification(dialogHost,NSAccessibilityLayoutChangedNotification); }
    if (menuHost.record) NSAccessibilityPostNotification(menuHost,NSAccessibilityLayoutChangedNotification);
}
int thc_accessibility_update(void *native_window, const char *json, size_t length) {
    if (!NSThread.isMainThread) return 0;
    if (!length) { thc_accessibility_close(); return 1; }
    if (!native_window || !json || length>2097152) goto invalid;
    @autoreleasepool {
        NSDictionary *snapshot=[NSJSONSerialization JSONObjectWithData:[NSData dataWithBytes:json length:length] options:0 error:nil];
        if (![snapshot isKindOfClass:NSDictionary.class]) goto invalid;
        if ([snapshot isKindOfClass:NSDictionary.class] && snapshot[@"dialog"]) return updateDialogAccessibility(native_window,snapshot);
        if (dialogPresent) return 1;
        if ([snapshot isKindOfClass:NSDictionary.class] && snapshot[@"menu"]) return updateMenuAccessibility(native_window,snapshot,length);
        if (menuPresent) return 1;
        if ([snapshot isKindOfClass:NSDictionary.class] && snapshot[@"source"]) return updateSourceAccessibility(native_window,snapshot,length);
        if ([snapshot isKindOfClass:NSDictionary.class] && snapshot[@"images"]) return updateCanvasAccessibility(native_window,snapshot);
        if (![snapshot isKindOfClass:NSDictionary.class] || !boolean(snapshot[@"readOnly"]) || ![snapshot[@"readOnly"] boolValue] || !integer(snapshot[@"revision"],9007199254740991)) goto invalid;
        NSArray *layout=snapshot[@"layout"],*values=snapshot[@"nodes"];
        if (![layout isKindOfClass:NSArray.class] || layout.count!=7 || ![values isKindOfClass:NSArray.class] || values.count>512) goto invalid;
        for (id n in layout) if (!integer(n,9007199254740991)) goto invalid;
        NSInteger cols=[layout[0] integerValue],rows=[layout[1] integerValue];
        if (cols<1 || cols>512 || rows<1 || rows>256 || !integer(snapshot[@"visibleStart"],65536) || !integer(snapshot[@"visibleCount"],256) || !integer(snapshot[@"logicalRows"],65536)) goto invalid;
        NSMutableDictionary<NSArray *,NSDictionary *> *records=[NSMutableDictionary new];
        NSDictionary *root=nil; NSMutableArray<NSDictionary *> *ordered=[NSMutableArray new];
        for (NSDictionary *node in values) {
            if (![node isKindOfClass:NSDictionary.class] || !identity(node[@"id"]) || !text(node[@"name"],256,NO) || !bounds(node[@"bounds"],cols,rows) ||
                !boolean(node[@"selected"]) || !boolean(node[@"focused"]) || !boolean(node[@"loading"]) || !boolean(node[@"moreChildren"]) || !nullableBoolean(node[@"expanded"]) ||
                !integer(node[@"generation"],9007199254740991) || !integer(node[@"level"],65) || !integer(node[@"posInSet"],32768) || !integer(node[@"childrenKnown"],32768) ||
                !([node[@"setSize"] isEqual:@(-1)] || integer(node[@"setSize"],32768)) ||
                !(node[@"index"]==NSNull.null || (integer(node[@"index"],65535) && [node[@"index"] integerValue]<[snapshot[@"logicalRows"] integerValue]))) goto invalid;
            NSArray *key=node[@"id"]; if (records[key]) goto invalid; records[key]=node;
            if ([node[@"role"] isEqual:@"tree"] && [key isEqual:@[@"sidebar"]] && node[@"parent"]==NSNull.null) root=node;
            else if ([node[@"role"] isEqual:@"treeitem"] && [key[0] isEqual:@"tree"] && identity(node[@"parent"]) && [node[@"level"] integerValue]>0 && [node[@"posInSet"] integerValue]>0) [ordered addObject:node];
            else goto invalid;
        }
        if (!ordered.count || ![snapshot[@"visibleCount"] integerValue]) { clearSidebarAccessibility(); return 1; }
        if (!root || root[@"bounds"]==NSNull.null) goto invalid;
        for (NSDictionary *node in ordered) {
            NSDictionary *parent=records[node[@"parent"]]; NSInteger level=1;
            while (parent && parent!=root && level<=65) { ++level; parent=records[parent[@"parent"]]; }
            if (parent!=root || level!=[node[@"level"] integerValue]) goto invalid;
        }
        [ordered sortUsingComparator:^NSComparisonResult(NSDictionary *a,NSDictionary *b) { NSInteger x=rowIndex(a),y=rowIndex(b); return x<y?NSOrderedAscending:x>y?NSOrderedDescending:NSOrderedSame; }];
        NSWindow *window=(__bridge NSWindow *)native_window;
        if (host && host.window!=window) thc_accessibility_close();
        if (!host) {
            host=[[HideAXHost alloc] initWithFrame:window.contentView.bounds];
            host.autoresizingMask=NSViewWidthSizable|NSViewHeightSizable;
            [window.contentView addSubview:host];
        }
        NSArray *oldSelected=[host.accessibilitySelectedRows copy];
        NSMutableDictionary<NSArray *,HideAXRow *> *nodes=[NSMutableDictionary new]; NSMutableArray<HideAXRow *> *newRows=[NSMutableArray new];
        for (NSDictionary *node in ordered) {
            HideAXRow *row=host.nodes[node[@"id"]] ?: [HideAXRow new];
            row.record=node; row.host=host; row.discloser=nil; row.disclosedRows=@[];
            nodes[node[@"id"]]=row; [newRows addObject:row];
        }
        NSMutableDictionary<NSArray *,NSMutableArray *> *children=[NSMutableDictionary new];
        for (HideAXRow *row in newRows) {
            NSArray *parent=row.record[@"parent"];
            row.discloser=nodes[parent];
            if (!children[parent]) children[parent]=[NSMutableArray new];
            [children[parent] addObject:row];
        }
        for (HideAXRow *row in newRows) row.disclosedRows=children[row.record[@"id"]] ?: @[];
        for (NSArray *key in host.nodes) if (!nodes[key]) [host.nodes[key] retire];
        host.record=root; host.nodes=nodes; host.rows=newRows;
        NSAccessibilityPostNotification(host,NSAccessibilityLayoutChangedNotification);
        if (![oldSelected isEqual:host.accessibilitySelectedRows]) NSAccessibilityPostNotification(host,NSAccessibilitySelectedRowsChangedNotification);
        return 1;
    }
invalid:
    thc_accessibility_close(); return 0;
}
