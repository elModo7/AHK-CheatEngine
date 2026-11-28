; OS Version ...: Windows 10+
; Recommended AutoHotkeyU64 for dealing with 64bit process
;@Ahk2Exe-SetName Ram Search Tool Neutron
;@Ahk2Exe-SetDescription Learn memory basics with AutoHotkey using a Neutron UI
;@Ahk2Exe-SetVersion 0.0.8
;@Ahk2Exe-SetCopyright Copyright (c) 2026`, elModo7 - VictorDevLog
;@Ahk2Exe-SetOrigFilename Ram Search Tool Neutron.exe

version := "0.0.8"
#NoEnv
#SingleInstance, Force
SetBatchLines, -1
#Persistent
DetectHiddenWindows, On
ListLines, Off
SetWorkingDir, %A_ScriptDir%

#Include %A_ScriptDir%\lib\Memory.ahk
#Include %A_ScriptDir%\lib\MemoryScan.ahk
#Include %A_ScriptDir%\lib\Neutron.ahk
#Include %A_ScriptDir%\lib\aboutScreen.ahk

global neutron, memory, addresses, searchBytes, comparePrevious, cancelSearch
global searchValue, searchSize, searchType, searchOffset, searchPID, searchProcessName
global rowsPerPage := 5000, searchPage := 1, scanBusy

addresses := {}
searchBytes := 1
comparePrevious := 0
cancelSearch := 0

Menu, Tray, NoStandard
Menu, Tray, Icon, shell32.dll, 13
Menu, Tray, Add, RAM Search Tool Info, ShowAboutLabel
Menu, Tray, Add, Exit, NeutronClose

neutron := new NeutronWindow()
neutron.Load("RAM Search Tool Neutron.html")
neutron.Gui("+LabelNeutron")
neutron.Show("w1040 h760", "RAM Search Tool Neutron v" version)
SetTimer, InitDashboard, -150
return

FileInstall, RAM Search Tool Neutron.html, RAM Search Tool Neutron.html

InitDashboard:
    SetStatus("Ready. Pick a process and start scanning.", "idle")
    UpdateMetrics(0, 0, 0, 0)
return

FirstSearch(neutron, event) {
    QueueSearch("First")
}

NextSearch(neutron, event) {
    QueueSearch("Next")
}

RefreshSearch(neutron, event) {
    QueueSearch("Refresh")
}

QueueSearch(action) {
    if (scanBusy)
        return
    scanBusy := true
    cancelSearch := false
    ; Return from the browser event before scanning so Cancel can be dispatched.
    job := Func("RunSearch").Bind(action)
    SetTimer, % job, -1
}

RunSearch(action) {
    try {
        if (!EnsureProcess())
            return
        if (action != "First" && !addresses.Count()) {
            SetStatus("Run a first search before refining or refreshing results.", "warn")
            return
        }
        ReadSearchForm(neutron, neutron.qs("#searchForm"))
        SetBusy(1)
        ClearResults()
        SetStatus(action = "First" ? "First search running..."
            : action = "Next" ? "Refining current results..." : "Refreshing current results...", "busy")
        UpdateProgress(0, 0, 0, 0)
        started := A_TickCount
        scan := new MemoryScan(memory)
        callback := Func("NeutronScanProgress")
        if (action = "First") {
            length := searchSize * 1024
            total := searchBytes > 0 ? Max(0, Floor(length) - searchBytes + 1) : 0
            addresses := scan.First(searchOffset, length, searchBytes, searchType, searchValue, callback)
        } else {
            total := addresses.Count()
            addresses := scan.Refine(addresses, searchBytes, action = "Refresh" ? action : searchType
                , searchValue, comparePrevious, callback)
        }
        elapsed := Round((A_TickCount - started) / 1000, 2)
        searchPage := 1
        rendered := RenderSearchPage()
        found := addresses.Count()
        UpdateProgress(scan.cancelled ? scan.processed : total, total, found, rendered)
        UpdateMetrics(found, scan.processed, elapsed, rendered)
        SetStatus((scan.cancelled ? "Canceled." : "Ready.") " Processed " scan.processed
            . " addresses in " elapsed " seconds. Found: " found ".", scan.cancelled ? "warn" : "ok")
    } finally {
        scanBusy := false
        SetBusy(0)
    }
}

NeutronScanProgress(processed, total, found) {
    UpdateProgress(processed, total, found, 0)
    Sleep, -1
    return cancelSearch
}

RequestCancel(neutron, event) {
    if (scanBusy)
        cancelSearch := true
}

SearchPage(neutron, step) {
    job := Func("ChangeSearchPage").Bind(step)
    SetTimer, % job, -1
}

ChangeSearchPage(step) {
    if (scanBusy)
        return
    searchPage := Min(Max(1, Ceil(addresses.Count() / rowsPerPage)), Max(1, searchPage + step))
    shown := RenderSearchPage()
    neutron.qs("#metricShown").innerText := shown
    neutron.qs("#shownInline").innerText := shown
}

ShowMemoryRegions(neutron, event) {
    SetTimer, RenderMemoryRegions, -1
}

RenderMemoryRegions() {
    if (scanBusy || !EnsureProcess())
        return
    scan := new MemoryScan(memory)
    regions := scan.RegionChoices()
    html := ""
    for _, row in regions.rows {
        html .= neutron.FormatHTML("<tr><td><button type=""button"" data-offset=""{}"" data-size=""{}"" onclick=""useMemoryRegion(this)"">{}</button></td><td>{}</td><td>{}</td><td>{}</td><td>{}</td></tr>"
            , row.start, row.size, row.start, row.end, row.size, row.permissions, row.kind)
    }
    if (html = "")
        html := "<tr><td colspan=""5"" class=""empty"">No readable regions found.</td></tr>"
    neutron.qs("#regionDetails").innerText := regions.detail
    neutron.qs("#regionRows").innerHTML := html
    SetPanelVisible("#regionPanel", 1)
}

ShowProcessPanel(neutron, event)
{
    if (scanBusy)
        return
    SetPanelVisible("#processPanel", 1)
    neutron.qs("#processSearch").focus()
}

CloseProcessPanel(neutron, event)
{
    SetPanelVisible("#processPanel", 0)
}

SearchProcesses(neutron, event)
{
    event.preventDefault()
    formData := neutron.GetFormData(event.target)
    query := formData.processSearch
    processList := WTSEnumProcesses()
    html := ""
    matches := 0

    for i, item in processList
    {
        if (query == "" || InStr(item.Process, query)) {
            html .= neutron.FormatHTML("<tr onclick=""chooseProcess(this, event)"" data-pid=""{}"" data-name=""{}""><td>{}</td><td>{}</td></tr>", item.PID, item.Process, item.PID, item.Process)
            matches++
        }
    }

    if (matches <= 0)
        html := "<tr><td colspan=""2"" class=""empty"">No process matched your search.</td></tr>"

    neutron.qs("#processRows").innerHTML := html
    neutron.qs("#processCount").innerText := matches " matches"
}

SelectProcess(neutron, event) {
    SetTimer, AttachSelectedProcess, -1
}

AttachSelectedProcess() {
    if (scanBusy)
        return
    selectedPid := neutron.wnd.selectedPid
    selectedName := neutron.wnd.selectedProcess
    if (selectedPid = "")
        return
    target := new Memory("ahk_pid " selectedPid, "pc")
    if (!target.pHndl) {
        SetPanelVisible("#processPanel", 0)
        SetStatus("Could not open the selected process for reading.", "warn")
        return
    }
    if (!IsObject(memory) || selectedPid != searchPID) {
        addresses := {}
        searchPage := 1
        RenderSearchPage()
        UpdateProgress(0, 0, 0, 0)
        UpdateMetrics(0, 0, 0, 0)
    }
    memory := target
    searchPID := selectedPid
    searchProcessName := selectedName
    neutron.qs("#processName").value := "[" searchPID "] " searchProcessName
    neutron.qs("#targetBadge").innerText := "PID " searchPID
    SetPanelVisible("#processPanel", 0)
    SetStatus("Attached to " searchProcessName " [" searchPID "].", "ok")
}

EditAddress(neutron, event)
{
    if (scanBusy)
        return

    address := neutron.wnd.selectedAddress
    value := neutron.wnd.selectedValue
    if (address == "")
        return

    neutron.qs("#editAddress").innerText := address
    neutron.qs("#editSize").innerText := searchBytes == 1 ? "1 byte" : searchBytes " bytes"
    neutron.qs("#editValue").value := value
    SetPanelVisible("#editPanel", 1)
    neutron.qs("#editValue").focus()
}

CloseEditPanel(neutron, event)
{
    SetPanelVisible("#editPanel", 0)
}

SetRamValue(neutron, event)
{
    event.preventDefault()
    SetTimer, WriteSelectedValue, -1
}

WriteSelectedValue() {
    if (scanBusy || !EnsureProcess())
        return

    address := neutron.qs("#editAddress").innerText
    value := neutron.qs("#editValue").value
    if (!memory.wmd(value, address, searchBytes)) {
        SetPanelVisible("#editPanel", 0)
        SetStatus("Could not write to " address ".", "warn")
        return
    }
    SetPanelVisible("#editPanel", 0)
    SetStatus("Wrote " value " to " address ".", "ok")
    QueueSearch("Refresh")
}

ShowAbout(neutron := "", event := "")
{
    global version
    showAboutScreen("RAM Search Tool Neutron v " version, "Small utility to learn memory basics with AutoHotkey and Neutron.`nAHK-L v1 is slow and NOT multithreaded, if you need a real RAM tool, you had better use something else.")
}

ShowAboutLabel:
    ShowAbout()
return

ReadSearchForm(neutron, formElement)
{
    global searchValue, searchBytes, searchSize, searchType, searchOffset, comparePrevious, rowsPerPage

    formData := neutron.GetFormData(formElement)
    searchValue := formData.searchValue + 0
    searchBytes := formData.searchBytes + 0
    searchSize := formData.searchSize + 0
    searchType := formData.searchType
    searchOffset := formData.searchOffset == "" ? 0 : formData.searchOffset + 0
    comparePrevious := formData.comparePrevious ? 1 : 0
    requested := Floor(formData.rowsPerPage + 0)
    rowsPerPage := requested > 0 ? Min(requested, 5000) : 5000
}

EnsureProcess()
{
    global memory
    if (!IsObject(memory) || !memory.pHndl) {
        SetStatus("Pick a target process first.", "warn")
        return 0
    }
    return 1
}

RenderSearchPage() {
    rows := MemoryScan.Page(addresses, searchPage, rowsPerPage)
    html := ""
    for _, row in rows {
        address := FHex(row.address)
        value := Format("{:d}", row.value)
        html .= neutron.FormatHTML("<tr ondblclick=""editAddress(this, event)"" data-address=""{}"" data-value=""{}""><td>{}</td><td>{}</td></tr>", address, value, address, value)
    }
    if (html = "")
        html := "<tr><td colspan=""2"" class=""empty"">No addresses to show.</td></tr>"
    neutron.qs("#resultsBody").innerHTML := html
    neutron.qs("#resultsScroll").scrollTop := 0
    pages := Max(1, Ceil(addresses.Count() / rowsPerPage))
    neutron.qs("#pageLabel").innerText := "Page " searchPage " / " pages
    neutron.qs("#previousPage").disabled := searchPage <= 1
    neutron.qs("#nextPage").disabled := searchPage >= pages
    return rows.Length()
}

ClearResults()
{
    global neutron
    neutron.qs("#resultsBody").innerHTML := "<tr><td colspan=""2"" class=""empty"">Scanning...</td></tr>"
}

UpdateProgress(current, total, found, rendered)
{
    global neutron
    pct := total > 0 ? Round((current * 100) / total, 0) : 0
    if (pct > 100)
        pct := 100
    neutron.qs("#progressBar").style.width := pct "%"
    neutron.qs("#progressLabel").innerText := pct "%"
    neutron.qs("#foundInline").innerText := found
    neutron.qs("#shownInline").innerText := rendered
}

UpdateMetrics(found, readCount, elapsed, rendered)
{
    global neutron
    neutron.qs("#metricFound").innerText := found
    neutron.qs("#metricRead").innerText := readCount
    neutron.qs("#metricTime").innerText := elapsed "s"
    neutron.qs("#metricShown").innerText := rendered
}

SetStatus(message, tone := "idle")
{
    global neutron
    neutron.qs("#statusText").innerText := message
    neutron.qs("#statusText").className := "status " tone
}

SetBusy(isBusy)
{
    global neutron
    neutron.qs("#app").className := isBusy ? "app busy" : "app"
}

SetPanelVisible(selector, visible)
{
    global neutron
    neutron.qs(selector).className := visible ? "panel panel-visible" : "panel"
}

NeutronClose:
NeutronEscape:
    ExitApp
return

WTSEnumProcesses()
{
    local tPtr := 0, pPtr := 0, nTTL := 0, arrList := []
    if !(DllCall("Wtsapi32\WTSEnumerateProcesses", "Ptr", 0, "Int", 0, "Int", 1, "PtrP", pPtr, "UInt*", nTTL))
        return arrList

    tPtr := pPtr
    loop % (nTTL)
    {
        arrList[A_Index, "PID"] := NumGet(tPtr + 4, "UInt")
        arrList[A_Index, "Process"] := StrGet(NumGet(tPtr + 8))
        tPtr += (A_PtrSize = 4 ? 16 : 24)
    }

    DllCall("Wtsapi32\WTSFreeMemory", "Ptr", pPtr)
    return arrList
}
