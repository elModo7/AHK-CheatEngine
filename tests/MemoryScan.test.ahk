#NoEnv
#SingleInstance Off
SetBatchLines, -1
ListLines, Off
#Include %A_ScriptDir%\..\lib\Memory.ahk
#Include %A_ScriptDir%\..\lib\MemoryScan.ahk

try {
    TestMemoryScan()
    FileAppend, % "PASS (" A_AhkVersion ", " A_PtrSize * 8 "-bit)`n", *
} catch error {
    FileAppend, % "FAIL line " error.Line ": " error.Message " " error.Extra "`n", **
    ExitApp, 1
}
ExitApp

TestMemoryScan() {
    pid := DllCall("GetCurrentProcessId", "UInt")
    target := new Memory("ahk_pid " pid)
    Assert(target.pHndl, "attach to test process")
    p := DllCall("VirtualAlloc", "Ptr", 0, "UPtr", 65536, "UInt", 0x3000, "UInt", 4, "UPtr")
    Assert(p, "allocate fixture")
    try {
        target.ram := p
        scan := new MemoryScan(target, 8)
        for _, endian in ["l", "b"] {
            target.setEndian(endian)
            scan := new MemoryScan(target, 8)
            for _, spec in [[1, 0xAB], [2, 0xABCD], [4, 0xABCDEFAA], [8, 0xFEDCBA9876543210]] {
                width := spec[1], value := spec[2]
                Assert(target.wmd(value, 7, width) && target.rmd(7, width) = value, "write and read " endian " " width)
                match := scan.First(0, 17, width, "Exact", value)
                Assert(match.Count() = 1 && match[7] = value, "unaligned block boundary")
                match := scan.First(0, 7 + width - 1, width, "Exact", value)
                Assert(!match.Count(), "value extends past exclusive end")
            }
        }

        target.setEndian("l")
        scan := new MemoryScan(target)
        page := scan.pageSize
        Assert(target.wmd(0x3412, page - 1, 2), "write across pages")
        Protect(p + page, page, 2)
        match := scan.First(page - 1, 2, 2, "Unknown", "")
        Assert(match.Count() = 1 && match[page - 1] = 0x3412, "value spans readable regions")

        Protect(p + 2 * page, page, 1)
        Protect(p + 3 * page, page, 0x104)
        match := scan.First(2 * page - 1, 2 * page + 3, 1, "Exact", 0)
        Assert(match.Count() = 3 && match.HasKey(4 * page), "skip inaccessible pages when searching zero")
        Assert(target.rmd(2 * page, 1) == "", "failed scalar read has no value")
        Assert(!target.wmd(1, 2 * page, 1), "failed scalar write is reported")

        scan.Reset()
        scan.QueryRegion(p + 4 * page)
        Protect(p + 5 * page, page, 1)
        VarSetCapacity(buffer, 3 * page)
        copied := scan.ReadWindow(p + 4 * page, 3 * page, &buffer, skip)
        Assert(copied = page && skip = 2 * page, "recover prefix after protection changes")
        Assert(scan.ReadWindow(p + 6 * page, page, &buffer, skip) = page, "recover suffix")
        Assert(scan.readCalls < 8, "recovery stays block based")

        regions := {}
        for _, row in scan.RegionChoices().rows {
            Assert(row.start + 0 != "" && row.end + 0 > row.start + 0, "parse selectable offsets")
            regions[row.start + 0] := row
        }
        Assert(regions[0].end + 0 = page && regions[0].size * 1024 = page, "process-relative selection")
        Assert(regions[0].permissions = "RW" && regions[0].kind = "Private", "writable private region")
        Assert(regions[page].permissions = "R", "read-only region")
        Assert(!regions.HasKey(2 * page) && !regions.HasKey(3 * page), "exclude no-access and guard")

        Assert(target.wmd(0x030201, 0, 3), "populate comparisons")
        candidates := {0: 1, 1: 1, 2: 4, 1000: 0}
        Expect(scan.Refine(candidates, 1, "Changed"), {1: 2, 2: 3}, "Changed")
        Assert(scan.readCalls = 2 && scan.bytesRequested = 4, "group nearby candidates and read sparse candidate alone")
        Expect(scan.Refine(candidates, 1, "Unchanged"), {0: 1, 1000: 0}, "Unchanged")
        Expect(scan.Refine(candidates, 1, "Bigger", "", true), {1: 2}, "Bigger previous")
        Expect(scan.Refine(candidates, 1, "Smaller", "", true), {2: 3}, "Smaller previous")
        Expect(scan.Refine(candidates, 1, "Bigger", 2), {2: 3}, "Bigger fixed")
        Expect(scan.Refine(candidates, 1, "Smaller", 1), {1000: 0}, "Smaller fixed")
        Expect(scan.Refine(candidates, 1, "Exact", 2), {1: 2}, "Exact")
        Expect(scan.Refine(candidates, 1, "Refresh"), {0: 1, 1: 2, 2: 3, 1000: 0}, "Refresh")

        scan := new MemoryScan(target, 8)
        progress := Func("CancelAfterFirstBatch").Bind(scan)
        partial := scan.First(0, 30, 1, "Unknown", "", progress)
        Assert(scan.cancelled && scan.processed = 8 && partial.Count() = 8, "First retains partial results")
        partial := scan.Refine(candidates, 1, "Changed", "", false, progress)
        Assert(scan.cancelled && scan.processed = 3 && partial.Count() = 2, "Next retains partial results")
        partial := scan.Refine(candidates, 1, "Refresh", "", false, progress)
        Assert(scan.cancelled && scan.processed = 3 && partial.Count() = 3, "Refresh retains partial results")
        all := scan.First(0, 2500, 1, "Unknown", "")
        second := MemoryScan.Page(all, 2)
        Assert(all.Count() = 2500 && MemoryScan.Page(all, 1).Length() = 2000, "page does not truncate candidates")
        Assert(second.Length() = 500 && second[1].address = 2000, "native second page")
        Assert(MemoryScan.Page(all, 2, 300)[1].address = 300, "custom Neutron page size")
    } finally {
        DllCall("VirtualFree", "Ptr", p, "UPtr", 0, "UInt", 0x8000)
    }
}

CancelAfterFirstBatch(scan, processed, total, found) {
    scan.lastUpdate := ""
    return processed > 0
}

Protect(address, length, protection) {
    Assert(DllCall("VirtualProtect", "Ptr", address, "UPtr", length, "UInt", protection, "UInt*", old), "protect fixture pages")
}

Expect(actual, expected, message) {
    Assert(actual.Count() = expected.Count(), message " count")
    for address, value in expected
        Assert(actual.HasKey(address) && actual[address] == value, message " value at " address)
}

Assert(condition, message) {
    if (!condition)
        throw Exception(message, -1)
}
