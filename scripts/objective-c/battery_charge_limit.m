#!/usr/bin/env scriptisto

// scriptisto-begin
// script_src: main.m
// build_cmd: clang -fobjc-arc -framework Foundation main.m -o ./script
// scriptisto-end

// Read and write macOS's native Charge Limit (MCL) and Optimized Battery
// Charging (OBC) through Apple's private PowerUI framework
// (PowerUISmartChargeClient -> com.apple.powerui.smartChargeManager XPC).
//
// No sudo and no direct SMC writes: changes stay in sync with System Settings
// -> Battery. On older macOS or hardware without native MCL, exits 2 so the
// zsh wrapper can fall back to the legacy SMC backend.
//
// Usage:
//   battery_charge_limit.m supported
//   battery_charge_limit.m status
//   battery_charge_limit.m set <percent>
//   battery_charge_limit.m enable
//   battery_charge_limit.m disable
//   battery_charge_limit.m temp-disable
//   battery_charge_limit.m obc-enable
//   battery_charge_limit.m obc-disable
//   battery_charge_limit.m obc-temp-disable
//
// Exit codes:
//   0  success
//   1  usage or runtime/XPC error
//   2  native MCL unsupported on this OS or hardware

#import <Foundation/Foundation.h>
#import <dlfcn.h>
#import <objc/message.h>
#import <stdio.h>
#import <stdlib.h>
#import <string.h>

static const int EXIT_UNSUPPORTED = 2;

static void die(int code, const char *fmt, ...) __attribute__((format(printf, 2, 3), noreturn));
static void die(int code, const char *fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    vfprintf(stderr, fmt, ap);
    fprintf(stderr, "\n");
    va_end(ap);
    exit(code);
}

static const char *stateName(unsigned long long state) {
    switch (state) {
        case 0: return "off";
        case 1: return "on";
        case 3: return "temp-off";
        default: return "unknown";
    }
}

static id createClient(void) {
    void *handle = dlopen("/System/Library/PrivateFrameworks/PowerUI.framework/PowerUI", RTLD_NOW);
    if (!handle) {
        die(EXIT_UNSUPPORTED, "battery_charge_limit: PowerUI.framework unavailable: %s", dlerror());
    }

    Class cls = NSClassFromString(@"PowerUISmartChargeClient");
    if (!cls) {
        die(EXIT_UNSUPPORTED, "battery_charge_limit: PowerUISmartChargeClient class missing");
    }

    SEL selAlloc = sel_registerName("alloc");
    SEL selInit = sel_registerName("initWithClientName:");
    if (![cls instancesRespondToSelector:selInit]) {
        die(EXIT_UNSUPPORTED, "battery_charge_limit: initWithClientName: missing");
    }

    id obj = ((id (*)(id, SEL))objc_msgSend)((id)cls, selAlloc);
    id client = ((id (*)(id, SEL, id))objc_msgSend)(obj, selInit, @"night.battery_charge_limit");
    if (!client) {
        die(EXIT_FAILURE, "battery_charge_limit: failed to initialize PowerUISmartChargeClient");
    }
    return client;
}

static BOOL checkSupported(id client) {
    SEL sel = sel_registerName("isMCLSupported");
    if (![client respondsToSelector:sel]) {
        return NO;
    }
    return ((BOOL (*)(id, SEL))objc_msgSend)(client, sel);
}

static NSArray *getAvailableLimits(id client, NSError **outErr) {
    SEL sel = sel_registerName("availableChargeLimitsWithError:");
    if (![client respondsToSelector:sel]) {
        return nil;
    }
    return ((id (*)(id, SEL, NSError **))objc_msgSend)(client, sel, outErr);
}

static BOOL callBoolErrorMethod(id client, const char *selName, NSError **outErr) {
    SEL sel = sel_registerName(selName);
    if (![client respondsToSelector:sel]) {
        die(EXIT_UNSUPPORTED, "battery_charge_limit: selector %s unsupported", selName);
    }
    return ((BOOL (*)(id, SEL, NSError **))objc_msgSend)(client, sel, outErr);
}

static void usage(void) {
    fprintf(stderr,
            "Usage: battery_charge_limit.m <command>\n"
            "  supported         exit 0 if native MCL is supported, 2 otherwise\n"
            "  status            print key=value status fields\n"
            "  set <percent>     set MCL limit (e.g. 80, 85, 90, 95, 100)\n"
            "  enable            enable MCL\n"
            "  disable           disable MCL permanently (100%%)\n"
            "  temp-disable      temporarily disable MCL until tomorrow 06:00\n"
            "  obc-enable        enable Optimized Battery Charging\n"
            "  obc-disable       disable Optimized Battery Charging\n"
            "  obc-temp-disable  temporarily disable Optimized Battery Charging\n");
}

int main(int argc, const char *argv[]) {
    @autoreleasepool {
        if (argc < 2) {
            usage();
            return EXIT_FAILURE;
        }

        const char *cmd = argv[1];
        if (strcmp(cmd, "-h") == 0 || strcmp(cmd, "--help") == 0) {
            usage();
            return EXIT_SUCCESS;
        }

        id client = createClient();
        BOOL supported = checkSupported(client);

        if (strcmp(cmd, "supported") == 0) {
            printf("%d\n", supported ? 1 : 0);
            return supported ? EXIT_SUCCESS : EXIT_UNSUPPORTED;
        }

        if (!supported) {
            die(EXIT_UNSUPPORTED, "battery_charge_limit: native Charge Limit (MCL) is not supported on this Mac");
        }

        if (strcmp(cmd, "status") == 0) {
            NSError *err = nil;
            SEL selLimit = sel_registerName("getMCLLimitWithError:");
            SEL selMclEn = sel_registerName("isMCLCurrentlyEnabled:");
            SEL selObcEn = sel_registerName("isSmartChargingCurrentlyEnabled:");

            if (![client respondsToSelector:selLimit] || ![client respondsToSelector:selMclEn]) {
                die(EXIT_UNSUPPORTED, "battery_charge_limit: MCL status selectors missing");
            }

            unsigned char mclLimit = ((unsigned char (*)(id, SEL, NSError **))objc_msgSend)(client, selLimit, &err);
            if (err) {
                die(EXIT_FAILURE, "battery_charge_limit: getMCLLimitWithError failed: %s",
                    [[err localizedDescription] UTF8String]);
            }

            err = nil;
            unsigned long long mclState = ((unsigned long long (*)(id, SEL, NSError **))objc_msgSend)(client, selMclEn, &err);
            if (err) {
                die(EXIT_FAILURE, "battery_charge_limit: isMCLCurrentlyEnabled failed: %s",
                    [[err localizedDescription] UTF8String]);
            }

            unsigned long long obcState = 0;
            BOOL hasObc = NO;
            if ([client respondsToSelector:selObcEn]) {
                err = nil;
                obcState = ((unsigned long long (*)(id, SEL, NSError **))objc_msgSend)(client, selObcEn, &err);
                if (!err) {
                    hasObc = YES;
                }
            }

            err = nil;
            NSArray *avail = getAvailableLimits(client, &err);
            NSMutableArray<NSString *> *availStrs = [NSMutableArray array];
            if ([avail isKindOfClass:[NSArray class]]) {
                for (id item in avail) {
                    [availStrs addObject:[NSString stringWithFormat:@"%@", item]];
                }
            }

            printf("supported=1\n");
            printf("mcl_state=%llu\n", mclState);
            printf("mcl_state_name=%s\n", stateName(mclState));
            printf("mcl_limit=%u\n", mclLimit);
            if (hasObc) {
                printf("obc_state=%llu\n", obcState);
                printf("obc_state_name=%s\n", stateName(obcState));
            }
            printf("available=%s\n", [[availStrs componentsJoinedByString:@","] UTF8String]);
            return EXIT_SUCCESS;
        }

        if (strcmp(cmd, "set") == 0) {
            if (argc < 3) {
                die(EXIT_FAILURE, "battery_charge_limit: set requires a percentage (e.g. 80, 85, 90, 95, 100)");
            }
            char *endp = NULL;
            long val = strtol(argv[2], &endp, 10);
            if (!endp || *endp != '\0' || val < 0 || val > 100) {
                die(EXIT_FAILURE, "battery_charge_limit: invalid percentage: %s", argv[2]);
            }

            NSError *err = nil;
            NSArray *avail = getAvailableLimits(client, &err);
            if ([avail isKindOfClass:[NSArray class]] && [avail count] > 0) {
                if (![avail containsObject:@(val)]) {
                    NSMutableArray<NSString *> *parts = [NSMutableArray array];
                    for (id item in avail) {
                        [parts addObject:[NSString stringWithFormat:@"%@", item]];
                    }
                    die(EXIT_FAILURE, "battery_charge_limit: %ld%% is not supported (available: %s)",
                        val, [[parts componentsJoinedByString:@", "] UTF8String]);
                }
            }

            SEL selSet = sel_registerName("setMCLLimit:error:");
            if (![client respondsToSelector:selSet]) {
                die(EXIT_UNSUPPORTED, "battery_charge_limit: setMCLLimit:error: missing");
            }
            err = nil;
            BOOL ok = ((BOOL (*)(id, SEL, unsigned char, NSError **))objc_msgSend)(client, selSet, (unsigned char)val, &err);
            if (!ok || err) {
                die(EXIT_FAILURE, "battery_charge_limit: setMCLLimit(%ld) failed: %s",
                    val, err ? [[err localizedDescription] UTF8String] : "unknown error");
            }
            return EXIT_SUCCESS;
        }

        if (strcmp(cmd, "enable") == 0) {
            NSError *err = nil;
            BOOL ok = callBoolErrorMethod(client, "enableMCL:", &err);
            if (!ok || err) {
                die(EXIT_FAILURE, "battery_charge_limit: enableMCL failed: %s",
                    err ? [[err localizedDescription] UTF8String] : "unknown error");
            }
            return EXIT_SUCCESS;
        }

        if (strcmp(cmd, "disable") == 0) {
            NSError *err = nil;
            BOOL ok = callBoolErrorMethod(client, "disableMCL:", &err);
            if (!ok || err) {
                die(EXIT_FAILURE, "battery_charge_limit: disableMCL failed: %s",
                    err ? [[err localizedDescription] UTF8String] : "unknown error");
            }
            return EXIT_SUCCESS;
        }

        if (strcmp(cmd, "temp-disable") == 0) {
            NSError *err = nil;
            BOOL ok = callBoolErrorMethod(client, "temporarilyDisableMCL:", &err);
            if (!ok || err) {
                die(EXIT_FAILURE, "battery_charge_limit: temporarilyDisableMCL failed: %s",
                    err ? [[err localizedDescription] UTF8String] : "unknown error");
            }
            return EXIT_SUCCESS;
        }

        if (strcmp(cmd, "obc-enable") == 0) {
            NSError *err = nil;
            BOOL ok = callBoolErrorMethod(client, "enableSmartCharging:", &err);
            if (!ok || err) {
                die(EXIT_FAILURE, "battery_charge_limit: enableSmartCharging failed: %s",
                    err ? [[err localizedDescription] UTF8String] : "unknown error");
            }
            return EXIT_SUCCESS;
        }

        if (strcmp(cmd, "obc-disable") == 0) {
            NSError *err = nil;
            BOOL ok = callBoolErrorMethod(client, "disableSmartCharging:", &err);
            if (!ok || err) {
                die(EXIT_FAILURE, "battery_charge_limit: disableSmartCharging failed: %s",
                    err ? [[err localizedDescription] UTF8String] : "unknown error");
            }
            return EXIT_SUCCESS;
        }

        if (strcmp(cmd, "obc-temp-disable") == 0) {
            NSError *err = nil;
            BOOL ok = callBoolErrorMethod(client, "temporarilyDisableSmartCharging:", &err);
            if (!ok || err) {
                die(EXIT_FAILURE, "battery_charge_limit: temporarilyDisableSmartCharging failed: %s",
                    err ? [[err localizedDescription] UTF8String] : "unknown error");
            }
            return EXIT_SUCCESS;
        }

        die(EXIT_FAILURE, "battery_charge_limit: unknown command: %s", cmd);
    }
}
