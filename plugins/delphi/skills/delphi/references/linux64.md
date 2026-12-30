# Linux64: Headless Builds and WSL Test Runs

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

Verified on 2026-12-10 with Delphi 13 (37.0) including the November Linux Patch and Ubuntu 24.04 in WSL
on the same Windows machine.

---

## 1. Headless Linux64 Build Without an IDE-Registered SDK

A normal Linux64 build gets its system library paths from the Linux SDK that the IDE manages. The IDE
stores that SDK under `%APPDATA%\Embarcadero\BDS\37.0\<sdkname>` and selects it through
`DefaultPlatformSDK` in `EnvOptions.proj`. On a build machine or in an automated session this entry can
be missing. Then the link fails with:

```
unable to find library -lgcc_s
unable to find library -lc
unable to find library -ldl
unable to find library -lpthread
unable to find library -lm
```

For Linux64, `CodeGear.Delphi.Targets` sets `DCC_SysLibRoot` from `$(Profile_sysroot)` and
`DCC_LibraryPath` from `$(Profile_LibraryPath)`. Pass both properties on the MSBuild command line and
the SDK does not need to be registered in the IDE:

```powershell
$sdk = "$env:USERPROFILE\Documents\Embarcadero\Studio\SDKs\ubuntu24.04.sdk"
msbuild MyProject.dproj /t:Build /p:Config=Release /p:Platform=Linux64 `
  "/p:Profile_sysroot=$sdk" `
  "/p:Profile_LibraryPath=$sdk\usr\lib\x86_64-linux-gnu;$sdk\lib\x86_64-linux-gnu;$sdk\lib64"
```

The repository's `DelphiBuildDPROJ.ps1` accepts the same properties through `-ExtraProperties`:

```powershell
.\DelphiBuildDPROJ.ps1 -ProjectFile MyProject.dproj -Config Release -Platform Linux64 -ExtraProperties @{
  Profile_sysroot = $sdk
  Profile_LibraryPath = "$sdk\usr\lib\x86_64-linux-gnu;$sdk\lib\x86_64-linux-gnu;$sdk\lib64"
}
```

When calling `dcclinux64` directly, use the equivalent compiler switches:

```
dcclinux64 --syslibroot:<SDK> --libpath:<SDK>\usr\lib\x86_64-linux-gnu;<SDK>\lib\x86_64-linux-gnu;<SDK>\lib64 ...
```

If the SDK has no `usr\lib\gcc\...` folder, the compiler emits hint `H2675` (directory not found).
This is only a hint and does not stop the build.

The output is an ELF binary in `build\Linux64\<Config>\` (SKILL.md §5), or in `Linux64\<Config>\` next to the
project file in projects that keep the IDE default.

---

## 2. The Linux SDK

The SDK is a copy of the libraries and startup objects from a Linux system, laid out like the Linux
root file system. It must contain at least:

| Path inside the SDK | Needed for |
|---|---|
| `usr/lib/x86_64-linux-gnu/`, `lib/x86_64-linux-gnu/` | `libc.so`, `libdl`, `libpthread`, `libm`, `libgcc_s`, startup objects `crt1.o`, `crti.o`, `crtn.o` |
| `lib64/ld-linux-x86-64.so.2` | dynamic linker that the ELF binary references |

The usual place on Windows is `%USERPROFILE%\Documents\Embarcadero\Studio\SDKs\<name>.sdk`. It can be pulled
from WSL on the same machine. The IDE's SDK Manager (Tools, Options, SDK Manager) can also pull and register
an SDK from a Linux machine. The copied Ubuntu 24.04 SDK used for the verification was about 1.8 GB.

Programs link against the glibc of the SDK. A binary built with an Ubuntu 24.04 SDK does not
necessarily run on older distributions.

---

## 3. WSL as Test Target on the Same Windows Machine

WSL can run the ELF directly from the NTFS build output through `/mnt/c/...`. No PAServer is needed
for building, running or testing:

```powershell
wsl.exe -d Ubuntu-24.04 -- /mnt/c/Projects/MyProject/build/Linux64/Release/MyProject
```

Use `wsl -l -v` to find the distribution name.

- **PAServer for Linux** is only needed when you want to deploy or debug from the IDE.
- **GUI apps (FMXLinux)** need WSLg, which is included in current WSL versions.
- Quote paths that contain spaces. From `wsl.exe` on the PowerShell side, keep the Linux path simple
  or pass it through `bash -c '...'`.

---

## 4. FMXLinux

- Install FMXLinux through GetIt. After installation, FMXLinux is in the Linux64 library search path
  under `...\CatalogRepository\FmxLinux\<version>\Lib\Release` and `Redist`.
- For parallel test runs with several FMX Linux instances, give each instance its own `HOME`:

```bash
./AppA &
HOME=/tmp/app2 ./AppB &
```

### Known issue (temporary, remove when fixed): second FMX Linux app crashes the first one

With **FMXLinux 1.84** (Delphi 13.2), every start rewrites `~/.fmxlinux/libfmux-1.0dev.so` in place.
The version string `LibVer` is `'1.0dev'`, so the check that should skip an existing library is never
true. An FMX Linux app that is already running has this file mapped and crashes with `SIGSEGV` when it
is truncated and rewritten. This happens with two different apps and with the same app started twice.

- Quality Portal: [RSS-6308](https://embt.atlassian.net/servicedesk/customer/portal/1/RSS-6308), "An incorrect version of LibVer in FMUX.Api causes the program to crash on Linux".
- Cause, workarounds and step-by-step patch: [FMXLinux 1.84: starting a second Linux app crashes the first one](https://www.developer-experts.net/en/blog/fmxlinux-libfmux-crash) ([Deutsch](https://www.developer-experts.net/de/blog/fmxlinux-libfmux-crash)).

Workarounds until Embarcadero ships a fix:

1. Separate `HOME` per instance (see above). Quick, but `HOME` also decides where the app stores settings.
2. Copy `FMUX.Api.pas` into the project and change `DeployLib` to write a temporary file and `rename`
   it over the target. Every FMXLinux app on that machine needs this patch.

Remove this subsection once RSS-6308 is fixed in a patch or FMXLinux update.

---

## 5. WSL DNS Pitfall

If `/etc/wsl.conf` has `generateResolvConf=false` and `/etc/resolv.conf` points to the local
systemd-resolved stub (`127.0.0.53`), name resolution fails when systemd-resolved has no upstream
server. The network itself works, only DNS fails.

Fix with a drop-in for systemd-resolved (needs sudo in WSL, ask the owner first):

```ini
# /etc/systemd/resolved.conf.d/10-wsl-dns.conf
[Resolve]
DNS=<LAN resolver>
FallbackDNS=1.1.1.1
```

Then restart `systemd-resolved` or run `wsl --shutdown` from Windows and check with `getent hosts github.com`.
