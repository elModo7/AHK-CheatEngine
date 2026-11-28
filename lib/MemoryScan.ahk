; Shared read-only search engine for the native and Neutron search tools (AHK v1).
class MemoryScan {
    BlockSize := 65536
    static RowsPerPage := 2000

    __New(target, blockSize := "") {
        this.baseAddress := target.detectAddressSpace(0)
        this.handle := target.pHndl
        this.bigEndian := target.endian = "b"
        if (blockSize >= 1)
            this.BlockSize := Floor(blockSize)
        VarSetCapacity(systemInfo, A_PtrSize = 8 ? 48 : 36)
        DllCall("GetSystemInfo", "Ptr", &systemInfo)
        this.pageSize := NumGet(systemInfo, 4, "UInt")
    }

    First(start, length, width, mode, wanted, progress := "") {
        results := {}
        this.Reset()
        if (width < 1 || width > length || width != Floor(width))
            return results
        if (start = "")
            start := 0
        total := Floor(length) - width + 1
        end := start + total
        address := start
        dataType := this.DataType(width)
        VarSetCapacity(buffer, Min(total, this.BlockSize) + width - 1)
        bufferPtr := &buffer
        while (address < end) {
            if (this.Checkpoint(progress, address - start, total, results))
                break
            starts := Min(this.BlockSize, end - address)
            available := this.ReadWindow(this.baseAddress + address, starts + width - 1, bufferPtr, skip)
            readable := Min(starts, available - width + 1)
            offset := 0
            while (offset < readable) {
                value := dataType != "" ? NumGet(bufferPtr + offset, 0, dataType)
                    : this.Decode(bufferPtr + offset, width)
                if (mode = "Exact" ? value == wanted
                    : mode = "Bigger" ? value > wanted
                    : mode = "Smaller" ? value < wanted : true)
                    results[address + offset] := value
                offset++
            }
            address += Min(starts, Max(offset, skip))
        }
        this.processed := address - start
        return results
    }

    Refine(candidates, width, mode, wanted := "", comparePrevious := false, progress := "") {
        results := {}
        this.Reset()
        if (!IsObject(candidates) || width < 1 || width != Floor(width) || mode = "Unknown")
            return results
        total := candidates.Count()
        dataType := this.DataType(width)
        VarSetCapacity(buffer, this.BlockSize + width - 1)
        bufferPtr := &buffer
        cursor := candidates._NewEnum()
        hasCandidate := cursor.Next(address, pendingPrevious)
        offsets := [], previousValues := []
        while (hasCandidate) {
            if (this.Checkpoint(progress, this.processed, total, results))
                break
            ; The numeric keys of an AHK v1 object enumerate in ascending order.
            groupStart := address
            groupEnd := address
            limit := groupStart + this.BlockSize
            count := 0
            while (hasCandidate && address < limit && address - groupEnd < width + 64) {
                count++
                groupEnd := address
                offsets[count] := address - groupStart
                previousValues[count] := pendingPrevious
                hasCandidate := cursor.Next(address, pendingPrevious)
            }
            windowEnd := 0
            holeEnd := 0
            Loop, %count% {
                offset := offsets[A_Index]
                if (offset + width > windowEnd) {
                    if (offset < holeEnd)
                        continue
                    windowStart := offset
                    physical := this.baseAddress + groupStart + offset
                    available := this.ReadWindow(physical, groupEnd - groupStart - offset + width, bufferPtr, skip)
                    windowEnd := offset + available
                    holeEnd := skip ? offset + skip : 0
                    if (available < width)
                        continue
                }
                ptr := bufferPtr + offset - windowStart
                value := dataType != "" ? NumGet(ptr + 0, 0, dataType) : this.Decode(ptr, width)
                previous := previousValues[A_Index]
                if (mode = "Refresh"
                    || (mode = "Exact" && value == wanted)
                    || (mode = "Bigger" && value > (comparePrevious ? previous : wanted))
                    || (mode = "Smaller" && value < (comparePrevious ? previous : wanted))
                    || (mode = "Changed" && value != previous)
                    || (mode = "Unchanged" && value == previous))
                    results[groupStart + offset] := value
            }
            this.processed += count
        }
        return results
    }

    Reset() {
        this.regionEnd := 0
        this.regionStart := 0
        this.processed := 0
        this.readCalls := 0
        this.bytesRequested := 0
        this.bytesRead := 0
        this.lastUpdate := ""
        this.cancelled := false
    }

    Page(results, page, rowsPerPage := "") {
        rows := []
        size := rowsPerPage ? rowsPerPage : this.RowsPerPage
        first := (page - 1) * size + 1
        last := first + size - 1
        for address, value in results {
            if (A_Index > last)
                break
            if (A_Index >= first)
                rows.Push({address: address, value: value})
        }
        return rows
    }

    Checkpoint(callback, processed, total, results) {
        if (IsObject(callback) && (this.lastUpdate = "" || A_TickCount - this.lastUpdate >= 50)) {
            this.lastUpdate := A_TickCount
            this.cancelled := callback.Call(processed, total, results.Count())
        }
        return this.cancelled
    }

    RegionChoices() {
        rows := []
        physical := 0
        loop {
            this.QueryRegion(physical)
            if (this.regionEnd <= physical)
                break
            if (this.regionReadable)
                rows.Push(this.RegionRow(this.regionStart - this.baseAddress, this.regionEnd - this.baseAddress))
            physical := this.regionEnd
        }
        detail := this.baseAddress ? "Offsets relative to " FHex(this.baseAddress) "." : "Absolute process addresses."
        return {rows: rows, detail: detail " End is exclusive."}
    }

    RegionRow(start, end) {
        static permissions := {2: "R", 4: "RW", 8: "RW (copy-on-write)"
            , 32: "RX", 64: "RWX", 128: "RWX (copy-on-write)"}
        static types := {131072: "Private", 262144: "Mapped", 16777216: "Image"}
        size := RTrim(RTrim(Format("{:.10f}", (end - start) / 1024.0), "0"), ".")
        return {start: FHex(start), end: FHex(end), size: size
            , permissions: permissions[this.regionProtect & 0xFF], kind: types[this.regionType]}
    }

    DataType(width) {
        if (!this.bigEndian || width = 1)
            return width = 1 ? "UChar" : width = 2 ? "UShort" : width = 4 ? "UInt" : width = 8 ? "Int64" : ""
        return ""
    }

    Decode(ptr, width) {
        value := 0
        if (this.bigEndian) {
            Loop, %width%
                value := (value << 8) | NumGet(ptr + A_Index - 1, 0, "UChar")
        } else {
            Loop, %width%
                value += NumGet(ptr + A_Index - 1, 0, "UChar") << (8 * (A_Index - 1))
        }
        return value
    }

    ; Return the contiguous readable prefix. If it ends at a hole, skip is
    ; the distance to the end of that hole, measured from the window start.
    ReadWindow(address, length, buffer, ByRef skip) {
        skip := 0
        done := 0
        while (done < length) {
            current := address + done
            if (current < this.regionStart || current >= this.regionEnd)
                this.QueryRegion(current)
            if (this.regionEnd <= current) {
                skip := length
                break
            }
            if (!this.regionReadable) {
                skip := this.regionEnd - address
                break
            }
            requested := Min(length - done, this.regionEnd - current)
            copied := this.Read(current, requested, buffer + done)
            if (copied = requested) {
                done += copied
                continue
            }

            ; Refresh the region after a partial copy or protection change.
            this.regionEnd := 0
            if (copied) {
                done += copied
                continue
            }
            this.QueryRegion(current)
            if (this.regionEnd > current && !this.regionReadable) {
                skip := this.regionEnd - address
                break
            }
            pageRemaining := this.pageSize - Mod(current, this.pageSize)
            if (requested > pageRemaining && this.regionReadable && this.regionEnd >= current + pageRemaining)
                copied := this.Read(current, pageRemaining, buffer + done)
            if (copied) {
                done += copied
                continue
            }
            this.regionEnd := 0
            skip := done + pageRemaining
            break
        }
        return done
    }

    QueryRegion(address) {
        ; Native MEMORY_BASIC_INFORMATION layouts on AHK x86 and x64.
        size := A_PtrSize = 8 ? 48 : 28
        VarSetCapacity(info, size)
        this.regionStart := address
        this.regionEnd := address
        if (address < 0 || (A_PtrSize = 4 && address > 0xFFFFFFFF))
            return
        written := DllCall("VirtualQueryEx", "Ptr", this.handle, "Ptr", address
            , "Ptr", &info, "UPtr", size, "UPtr")
        offset := A_PtrSize = 8 ? 24 : 12
        if (written < offset + A_PtrSize + 12)
            return
        this.regionStart := NumGet(info, 0, "UPtr")
        this.regionEnd := this.regionStart + NumGet(info, offset, "UPtr")
        state := NumGet(info, offset + A_PtrSize, "UInt")
        protect := NumGet(info, offset + A_PtrSize + 4, "UInt")
        this.regionProtect := protect
        this.regionType := NumGet(info, offset + A_PtrSize + 8, "UInt")
        access := protect & 0xFF
        this.regionReadable := state = 0x1000 && !(protect & 0x100)
            && (access = 2 || access = 4 || access = 8 || access = 0x20 || access = 0x40 || access = 0x80)
    }

    Read(address, size, buffer) {
        copied := 0
        ok := DllCall("ReadProcessMemory", "Ptr", this.handle, "Ptr", address
            , "Ptr", buffer, "UPtr", size, "UPtr*", copied, "Int")
        this.readCalls++
        this.bytesRequested += size
        this.bytesRead += copied
        return copied <= size && (ok || copied < size) ? copied : 0
    }
}
