; Shared ListView UI for the two native search demos.
cancelCurrentSearch:
    if (scanBusy)
        cancelSearch := true
return

previousSearchPage:
    if (!scanBusy && searchPage > 1) {
        searchPage--
        RenderNativeSearch()
    }
return

nextSearchPage:
    if (!scanBusy && searchPage * MemoryScan.RowsPerPage < addresses.Count()) {
        searchPage++
        RenderNativeSearch()
    }
return

memoryRegionList:
    if (A_GuiEvent = "DoubleClick" && A_EventInfo)
        Gosub, useMemoryRegion
return

useMemoryRegion:
    Gui, regionPicker:Default
    row := LV_GetNext()
    if (!row)
        return
    LV_GetText(regionOffset, row, 1)
    LV_GetText(regionSize, row, 3)
    GuiControl, 1:, searchOffset, % regionOffset
    GuiControl, 1:, searchSize, % regionSize
    Gosub, regionPickerGuiClose
return

regionPickerGuiEscape:
regionPickerGuiClose:
    Gui, 1:-Disabled
    Gui, regionPicker:Destroy
return

ShowNativeMemoryRegions(target) {
    global scanBusy
    if (scanBusy)
        return
    Gui, 1:Default
    if (!IsObject(target) || !target.pHndl) {
        SB_SetText("Select a readable process first.")
        return
    }
    Thread, NoTimers
    scan := new MemoryScan(target)
    regions := scan.RegionChoices()
    Gui, regionPicker:+Owner1 +ToolWindow
    Gui, regionPicker:Default
    Gui, Add, Text, w660, % regions.detail
    Gui, Add, ListView, w660 r15 -Multi +Grid gmemoryRegionList, Start|End (exclusive)|Size (KiB)|Permissions|Type
    for _, row in regions.rows
        LV_Add("", row.start, row.end, row.size, row.permissions, row.kind)
    if (regions.rows.Length())
        LV_Modify(1, "Select Focus")
    LV_ModifyCol(1, 143)
    LV_ModifyCol(2, 143)
    LV_ModifyCol(3, 100)
    LV_ModifyCol(4, 175)
    LV_ModifyCol(5, 75)
    Gui, Add, Text, xm, % regions.rows.Length() ? regions.rows.Length() " readable regions" : "No readable regions found."
    Gui, Add, Button, xm Default guseMemoryRegion, Use Region
    Gui, Add, Button, x+8 gregionPickerGuiClose, Cancel
    Gui, 1:+Disabled
    Gui, Show,, Memory Regions
}

RunNativeSearch(action, target) {
    global addresses, scanBusy, cancelSearch, searchPage
    global searchBytes, searchValue, searchType, searchSize, searchOffset, comparePrevious
    if (scanBusy)
        return
    if (!IsObject(target) || !target.pHndl) {
        SB_SetText("Select a readable process first.")
        return
    }
    if (action != "First" && !IsObject(addresses))
        return

    scanBusy := true
    try {
        cancelSearch := false
        Thread, NoTimers
        Gui, 1:Default
        if (action != "Refresh")
            Gui, Submit, NoHide
        SB_SetParts(500)
        SB_SetText("Scanning...", 2)
        started := A_TickCount
        scan := new MemoryScan(target)
        if (action = "First")
            addresses := scan.First(searchOffset + 0, searchSize * 1024, searchBytes * 1
                , searchType, searchValue, Func("NativeScanProgress"))
        else
            addresses := scan.Refine(addresses, searchBytes * 1, action = "Refresh" ? action : searchType
                , searchValue, comparePrevious, Func("NativeScanProgress"))

        searchPage := 1
        SB_SetProgress(0, 1, "Hide")
        SB_SetParts(110, 360)
        SB_SetText(scan.cancelled ? "Cancelled." : "Ready.", 1)
        SB_SetText("Processed " scan.processed " in " Round((A_TickCount - started) / 1000, 2) " seconds.", 2)
        SB_SetText("Found: " addresses.Count(), 3)
        RenderNativeSearch()
    } finally {
        scanBusy := false
    }
}

NativeScanProgress(processed, total, found) {
    global cancelSearch
    percent := total ? Round(processed * 100 / total) : 0
    SB_SetProgress(percent, 1, "Show")
    SB_SetText("Found: " found, 2)
    Sleep, -1
    return cancelSearch
}

RenderNativeSearch() {
    global addresses, searchPage
    Gui, 1:Default
    Gui, ListView, memoryListView
    GuiControl, -Redraw, memoryListView
    LV_Delete()
    for _, row in MemoryScan.Page(addresses, searchPage)
        LV_Add("", FHex(row.address), row.value)
    GuiControl, +Redraw, memoryListView
    pages := Max(1, Ceil(addresses.Count() / MemoryScan.RowsPerPage))
    GuiControl,, searchPageText, % "Page " searchPage " / " pages
    GuiControl, % searchPage > 1 ? "Enable" : "Disable", prevPageButton
    GuiControl, % searchPage < pages ? "Enable" : "Disable", nextPageButton
}
