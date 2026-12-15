module StorageRegression

open System
open System.IO
open System.Text
open System.Diagnostics
open System.Threading.Tasks
open Rbt.Git

let private value = function Ok x -> x | Error e -> failwith e
let private check condition message = if not condition then failwith message
let private git dir (args: string list) =
    let info = ProcessStartInfo("git")
    info.WorkingDirectory <- dir
    info.RedirectStandardOutput <- true
    info.RedirectStandardError <- true
    for arg in args do info.ArgumentList.Add arg
    use gitProcess = Process.Start info
    let stdout = gitProcess.StandardOutput.ReadToEnd()
    let stderr = gitProcess.StandardError.ReadToEnd()
    gitProcess.WaitForExit()
    if gitProcess.ExitCode <> 0 then failwithf "git failed: %s" stderr
    stdout.Trim()

type private NoReadPastEnd(data: byte[]) =
    inherit MemoryStream(data)
    override this.Read(buffer, offset, count) =
        if count > 0 && this.Position = this.Length then failwith "read past trailer"
        base.Read(buffer, offset, count)
    override this.ReadByte() =
        if this.Position = this.Length then failwith "read past trailer"
        base.ReadByte()

let run () =
    let root = Path.Combine(Path.GetTempPath(), "rbt-storage-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory root |> ignore
    try
        let repo = Repository.initBare (Path.Combine(root, "repo.git")) |> value
        let signature = { Name = "Test"; Email = "test@example.com"; Time = DateTimeOffset.FromUnixTimeSeconds(1L) }
        let content = Encoding.UTF8.GetBytes "same object"
        let writes = [| for _ in 1 .. 20 -> Task.Run(fun () -> ObjectWriter.writeBlob repo content |> value) |]
        Task.WaitAll(writes |> Array.map (fun t -> t :> Task))
        let blob = writes.[0].Result
        check (writes |> Array.forall (fun t -> t.Result = blob)) "concurrent loose writes disagreed"
        check (git repo.GitDir ["cat-file"; "-p"; blob] = "same object") "Git cannot read loose object"
        let tree = ObjectWriter.writeTree repo [| { Mode = 0o100644; Path = "file"; Hash = blob } |] |> value
        let commit tree parents = ObjectWriter.writeCommit repo { Tree = tree; Parents = parents; Author = signature; Committer = signature; Message = "test\n" } |> value
        let parent = commit tree [||]
        let tip = commit tree [| parent |]
        let tag target kind name = ObjectWriter.writeTag repo { Object = target; ObjectType = kind; Tag = name; Tagger = signature; Message = "tag\n" } |> value
        let inner = tag tip "commit" "inner"
        let outer = tag inner "tag" "outer"
        let closure = PackWriter.objectClosure repo [| outer |] [||] |> Set.ofArray
        check (Set.isSubset (Set.ofList [outer; inner; tip; parent; tree; blob]) closure) "nested tag closure is incomplete"
        let shallow, boundaries = PackWriter.objectClosureShallow repo [| outer |] 1
        check (Set.isSubset (Set.ofList [outer; inner; tip; tree; blob]) (Set.ofArray shallow)) "shallow tag closure is incomplete"
        check (boundaries = [| tip |]) "shallow boundary is incorrect"
        check (Set.isSubset (Set.ofList [tree; blob]) (PackWriter.objectClosure repo [| tree |] [||] |> Set.ofArray)) "tree tip closure is incomplete"
        let longRepo = Repository.initBare (Path.Combine(root, "long.git")) |> value
        let longTree = ObjectWriter.writeTree longRepo [||] |> value
        let writeLong parents =
            ObjectWriter.writeCommit longRepo { Tree = longTree; Parents = parents; Author = signature; Committer = signature; Message = "long\n" } |> value
        let first = writeLong [||]
        let mutable longTip = first
        for _ in 1 .. 1500 do longTip <- writeLong [| longTip |]
        let longClosure = PackWriter.objectClosure longRepo [| longTip |] [||] |> Set.ofArray
        check (longClosure.Contains first && longClosure.Contains longTip) "long commit history closure is incomplete"
        // An incremental fetch must cost the new history, not the repository:
        // 0.2.0 walked every object reachable from the haves first, so a fetch
        // of one commit from a large repository ran for minutes with no output.
        let fetchRepo = Repository.initBare (Path.Combine(root, "fetch.git")) |> value
        let at seconds = { signature with Time = DateTimeOffset.FromUnixTimeSeconds(1_000_000L + int64 seconds) }
        let shared = ObjectWriter.writeBlob fetchRepo (Encoding.UTF8.GetBytes "shared") |> value
        let snapshot i =
            let own = ObjectWriter.writeBlob fetchRepo (Encoding.UTF8.GetBytes(sprintf "commit %d" i)) |> value
            let sub = ObjectWriter.writeTree fetchRepo [| { Mode = 0o100644; Path = "own"; Hash = own } |] |> value
            ObjectWriter.writeTree fetchRepo [| { Mode = 0o100644; Path = "shared"; Hash = shared }; { Mode = 0o040000; Path = "sub"; Hash = sub } |] |> value, own, sub
        let commitAt i parents =
            let tree, _, _ = snapshot i
            ObjectWriter.writeCommit fetchRepo { Tree = tree; Parents = parents; Author = at i; Committer = at i; Message = sprintf "c%d\n" i } |> value
        let history = ResizeArray<GitHash>()
        history.Add(commitAt 0 [||])
        for i in 1 .. 2000 do history.Add(commitAt i [| history.[i - 1] |])
        let have = history.[1999]
        let next = history.[2000]
        let nextTree, nextOwn, nextSub = snapshot 2000
        let incremental = PackWriter.objectClosure fetchRepo [| next |] [| have |] |> Set.ofArray
        check (incremental = Set.ofList [ next; nextTree; nextOwn; nextSub ]) (sprintf "incremental closure sent %d objects, expected 4" incremental.Count)
        // A side branch forked deep in history and merged into the tip: its
        // commits are new, the fork point and everything below it are not.
        let side = commitAt 2001 [| history.[10] |]
        let merge = commitAt 2002 [| next; side |]
        let merged = PackWriter.objectClosure fetchRepo [| merge |] [| have |] |> Set.ofArray
        check (merged.Contains merge && merged.Contains side && merged.Contains next) "merge closure is missing new commits"
        check (not (merged.Contains history.[10]) && not (merged.Contains history.[1999]) && not (merged.Contains shared)) "merge closure resent common history"
        // A shallow client lacks the parents of its shallow commits, so the
        // fork point below its boundary must be sent with the side branch.
        let shallowMerged = PackWriter.objectClosureFor fetchRepo [| merge |] [| have |] [ history.[1990] ] |> Set.ofArray
        check (shallowMerged.Contains side && shallowMerged.Contains history.[10] && shallowMerged.Contains history.[0]) "shallow client closure omitted history below its boundary"
        check (not (shallowMerged.Contains history.[1995])) "shallow client closure resent commits above its boundary"
        check (PackWriter.objectClosure fetchRepo [| have |] [| have |] = [||]) "closure of a common tip is not empty"
        check ((PackWriter.objectClosure fetchRepo [| next |] [| String.replicate 40 "2" |] |> Set.ofArray).Contains history.[0]) "closure with an unknown have is incomplete"
        // Reachable fsck of a packed repository reads through one pack session.
        // 0.2.1 opened a session (indexing the whole pack) per object, so a
        // replica check of a 66k-object repository ran for most of an hour.
        References.writeDirectAtomic fetchRepo "refs/heads/master" merge |> value
        git fetchRepo.GitDir ["repack"; "-a"; "-d"; "-q"] |> ignore
        check (Directory.EnumerateFiles(Repository.getPackDir fetchRepo, "*.pack") |> Seq.length = 1) "repack did not produce one pack"
        let packedSnapshot = References.snapshot fetchRepo RefPolicy.Replication |> value
        let fsckTimer = Stopwatch.StartNew()
        let packedReport = Fsck.verifyReachable fetchRepo packedSnapshot |> value
        fsckTimer.Stop()
        check packedReport.IsValid (sprintf "packed reachable fsck reported %A" packedReport.Issues)
        check (packedReport.ObjectsChecked > 8000) (sprintf "packed reachable fsck checked %d objects" packedReport.ObjectsChecked)
        // Quadratic reads took tens of seconds here; one session takes well under one.
        check (fsckTimer.Elapsed < TimeSpan.FromSeconds 10.0) (sprintf "packed reachable fsck took %O" fsckTimer.Elapsed)
        let missing = String.replicate 40 "1"
        use output = new MemoryStream()
        let mutable failed = false
        let badRepo = Repository.initBare (Path.Combine(root, "bad.git")) |> value
        let badBlob = ObjectWriter.writeBlob badRepo content |> value
        let badTree = ObjectWriter.writeTree badRepo [| { Mode = 0o040000; Path = "a"; Hash = badBlob }; { Mode = 0o100644; Path = "b"; Hash = badBlob } |] |> value
        let badSnapshot = { Head = Symbolic "refs/heads/missing"; Refs = Map.ofList [ "refs/heads/test", badTree ]; Digest = "" }
        let report = Fsck.verifyReachable badRepo badSnapshot |> value
        check (not report.IsValid) "fsck missed conflicting edge types on a repeated object"
        let quarantine = Repository.initBare (Path.Combine(root, "overlay.git")) |> value
        let missingCommit = ObjectWriter.writeCommit badRepo { Tree = missing; Parents = [||]; Author = signature; Committer = signature; Message = "missing\n" } |> value
        let overlayReport = Fsck.verifyReachableOverlay badRepo quarantine (Map.ofList [ "refs/heads/test", missingCommit ]) Seq.empty |> value
        check (not overlayReport.IsValid) "full overlay missed missing historical object"
        let malformed = ObjectWriter.writeRaw quarantine "tree" [| 1uy |] |> value
        let extraReport = Fsck.verifyReachableOverlay badRepo quarantine Map.empty [ malformed ] |> value
        check (not extraReport.IsValid) "full overlay accepted malformed unreachable introduced object"
        try PackStream.writeTo repo [| missing |] false false output with _ -> failed <- true
        check failed "streaming missing object succeeded"
        let loose = Repository.getLooseObjectPath repo blob
        let packDir = Repository.getPackDir repo
        Directory.CreateDirectory packDir |> ignore
        let badIndex = Path.Combine(packDir, "pack-bad.idx")
        File.WriteAllBytes(badIndex, [| 1uy; 2uy |])
        let baseContent = Encoding.ASCII.GetBytes "abc"
        let baseHash = Hashing.hashRaw "blob" baseContent
        let delta = [| 3uy; 4uy; 0x90uy; 3uy; 1uy; byte 'd' |]
        use packBody = new MemoryStream()
        packBody.Write("PACK"B)
        packBody.Write([| 0uy; 0uy; 0uy; 2uy; 0uy; 0uy; 0uy; 2uy; 0x76uy |])
        let baseHashBytes = Convert.FromHexString baseHash
        packBody.Write(baseHashBytes, 0, baseHashBytes.Length)
        packBody.Write(Compression.compress delta)
        packBody.WriteByte(0x33uy)
        packBody.Write(Compression.compress baseContent)
        let body = packBody.ToArray()
        let forwardPack = Array.append body (System.Security.Cryptography.SHA1.HashData body)
        let other = Repository.initBare (Path.Combine(root, "other.git")) |> value
        let unpacked = PackWriter.unpackPack other forwardPack |> value
        let target = Hashing.hashRaw "blob" (Encoding.ASCII.GetBytes "abcd")
        check (Array.contains target unpacked) "forward REF_DELTA was not unpacked"
        let third = Repository.initBare (Path.Combine(root, "third.git")) |> value
        use input = new MemoryStream(forwardPack)
        use counting = new PackData.CountingStream(input)
        let streamed = PackWriter.unpackPackStream third counting |> value
        check (Array.contains target streamed) "streamed forward REF_DELTA was not unpacked"
        let fourth = Repository.initBare (Path.Combine(root, "fourth.git")) |> value
        use noReadPastEnd = new NoReadPastEnd(forwardPack)
        use bounded = new PackData.CountingStream(noReadPastEnd)
        check (PackWriter.unpackPackStream fourth bounded |> Result.isOk) "stream unpack read beyond its trailer"
        check (Result.isError (PackWriter.unpackPack fourth (Array.append forwardPack [| 1uy |]))) "byte-array unpack accepted trailing data"
        let damaged = Array.copy forwardPack
        damaged.[damaged.Length - 1] <- damaged.[damaged.Length - 1] ^^^ 1uy
        let rejected = Repository.initBare (Path.Combine(root, "rejected.git")) |> value
        check (Result.isError (PackWriter.unpackPack rejected damaged)) "bad pack checksum was accepted"
        check (Directory.GetDirectories(Repository.getObjectsDir rejected, "tmp-unpack-*").Length = 0) "failed unpack left staging files"
        check (not (ReadObjects.objectExists rejected target)) "bad pack wrote objects before validation"
        check (Result.isError (Gc.repack repo)) "repack accepted bad index"
        check (File.Exists loose && File.Exists badIndex) "failed repack deleted inputs"
        File.Delete badIndex
        Gc.repack repo |> value |> ignore
        check (git repo.GitDir ["cat-file"; "-p"; blob] = "same object") "Git cannot read repacked object"
        git repo.GitDir ["fsck"; "--full"; "--no-reflogs"] |> ignore

        // Receive > 64 object pack containing OFS_DELTA, forward REF_DELTA, and thin REF_DELTA.
        let largeRepo = Repository.initBare (Path.Combine(root, "large.git")) |> value
        let extBaseContent = Encoding.ASCII.GetBytes "abc"
        let extBaseHash = ObjectWriter.writeBlob largeRepo extBaseContent |> value
        let zeroHash = String('0', 40)
        let writePackObjHeader (s: Stream) (typeId: int) (sz: int) =
            let mutable b = ((typeId <<< 4) &&& 0x70) ||| (sz &&& 0x0f)
            let mutable remSz = sz >>> 4
            if remSz > 0 then b <- b ||| 0x80
            s.WriteByte(byte b)
            while remSz > 0 do
                let mutable c = remSz &&& 0x7f
                remSz <- remSz >>> 7
                if remSz > 0 then c <- c ||| 0x80
                s.WriteByte(byte c)
        let writeOfsRel (s: Stream) (rel: int) =
            let mutable v = rel
            let bytes = System.Collections.Generic.List<byte>()
            bytes.Add(byte (v &&& 0x7f))
            v <- v >>> 7
            while v > 0 do
                v <- v - 1
                bytes.Add(byte ((v &&& 0x7f) ||| 0x80))
                v <- v >>> 7
            for idx = bytes.Count - 1 downto 0 do s.WriteByte bytes.[idx]

        let fwdBaseContent = Encoding.ASCII.GetBytes "xyz"
        let fwdBaseHash = Hashing.hashRaw "blob" fwdBaseContent
        let thinDelta = [| 3uy; 4uy; 0x90uy; 3uy; 1uy; byte 'd' |]
        let thinTargetHash = Hashing.hashRaw "blob" (Encoding.ASCII.GetBytes "abcd")
        let fwdDelta = [| 3uy; 4uy; 0x90uy; 3uy; 1uy; byte 'w' |]
        let fwdTargetHash = Hashing.hashRaw "blob" (Encoding.ASCII.GetBytes "xyzw")
        let ofsBaseContent = Encoding.ASCII.GetBytes "mno"
        let ofsTargetHash = Hashing.hashRaw "blob" (Encoding.ASCII.GetBytes "mnoz")
        let ofsDelta = [| 3uy; 4uy; 0x90uy; 3uy; 1uy; byte 'z' |]

        let extraBlobs =
            [| for i in 0 .. 63 ->
                let c = Encoding.ASCII.GetBytes(sprintf "bulk-blob-%03d" i)
                sprintf "b%03d" i, Hashing.hashRaw "blob" c, c |]
        let treeEntries =
            [| yield! (extraBlobs |> Array.map (fun (n, h, _) -> { Mode = 0o100644; Path = n; Hash = h }))
               yield { Mode = 0o100644; Path = "extd"; Hash = thinTargetHash }
               yield { Mode = 0o100644; Path = "fwdd"; Hash = fwdTargetHash }
               yield { Mode = 0o100644; Path = "ofsd"; Hash = ofsTargetHash } |]
        let writeBytes (s: Stream) (bytes: byte[]) = s.Write(bytes, 0, bytes.Length)
        use treeMs = new MemoryStream()
        for e in treeEntries do
            let modeStr = Convert.ToString(e.Mode, 8)
            writeBytes treeMs (Encoding.ASCII.GetBytes $"{modeStr} {e.Path}\000")
            writeBytes treeMs (Convert.FromHexString e.Hash)
        let largeTreeContent = treeMs.ToArray()
        let largeTreeHash = Hashing.hashRaw "tree" largeTreeContent
        let commitText =
            sprintf "tree %s\nauthor %s <%s> %d +0000\ncommitter %s <%s> %d +0000\n\nlarge indexed pack\n"
                largeTreeHash signature.Name signature.Email 1L signature.Name signature.Email 1L
        let largeCommitContent = Encoding.UTF8.GetBytes commitText
        let largeCommitHash = Hashing.hashRaw "commit" largeCommitContent

        let objectCount = extraBlobs.Length + 7 // ofsBase, ofsDelta, thinDelta, fwdDelta, fwdBase, tree, commit = 71 > 64
        use largeBody = new MemoryStream()
        largeBody.Write("PACK"B)
        writeBytes largeBody [| 0uy; 0uy; 0uy; 2uy |]
        writeBytes largeBody [| byte (objectCount >>> 24); byte (objectCount >>> 16); byte (objectCount >>> 8); byte objectCount |]
        for _, _, c in extraBlobs do
            writePackObjHeader largeBody 3 c.Length
            writeBytes largeBody (Compression.compress c)
        let ofsBaseOffset = int largeBody.Position
        writePackObjHeader largeBody 3 ofsBaseContent.Length
        writeBytes largeBody (Compression.compress ofsBaseContent)
        let ofsDeltaOffset = int largeBody.Position
        writePackObjHeader largeBody 6 ofsDelta.Length
        writeOfsRel largeBody (ofsDeltaOffset - ofsBaseOffset)
        writeBytes largeBody (Compression.compress ofsDelta)
        writePackObjHeader largeBody 7 thinDelta.Length
        writeBytes largeBody (Convert.FromHexString extBaseHash)
        writeBytes largeBody (Compression.compress thinDelta)
        writePackObjHeader largeBody 7 fwdDelta.Length
        writeBytes largeBody (Convert.FromHexString fwdBaseHash)
        writeBytes largeBody (Compression.compress fwdDelta)
        writePackObjHeader largeBody 3 fwdBaseContent.Length
        writeBytes largeBody (Compression.compress fwdBaseContent)
        writePackObjHeader largeBody 2 largeTreeContent.Length
        writeBytes largeBody (Compression.compress largeTreeContent)
        writePackObjHeader largeBody 1 largeCommitContent.Length
        writeBytes largeBody (Compression.compress largeCommitContent)

        let rawLarge = largeBody.ToArray()
        let largePack = Array.append rawLarge (System.Security.Cryptography.SHA1.HashData rawLarge)
        use pushReq = new MemoryStream()
        PktLine.writeStr pushReq $"{zeroHash} {largeCommitHash} refs/heads/large\000report-status\n"
        PktLine.writeFlush pushReq
        pushReq.Write(largePack, 0, largePack.Length)
        pushReq.Position <- 0L
        use pushResp = new MemoryStream()
        SmartHttp.receivePackStream largeRepo pushReq pushResp
        let pushRespStr = Encoding.UTF8.GetString(pushResp.ToArray())
        check (pushRespStr.Contains "unpack ok\n" && pushRespStr.Contains "ok refs/heads/large\n") $"large receive-pack failed: {pushRespStr}"
        let promotedPacks = Repository.packFilesExist largeRepo
        check (promotedPacks.Length = 1) $"expected 1 promoted pack, got {promotedPacks.Length}"
        check (Directory.GetFiles(Repository.getPackDir largeRepo, "tmp-*").Length = 0) "tmp files left in pack directory"
        check (PackStore.tryRead largeRepo largeCommitHash |> Option.isSome) "promoted indexed pack unreadable via PackStore"
        check (PackStore.tryRead largeRepo thinTargetHash |> Option.isSome) "thin REF_DELTA target unreadable via PackStore"
        check (PackStore.tryRead largeRepo fwdTargetHash |> Option.isSome) "forward REF_DELTA target unreadable via PackStore"
        check (PackStore.tryRead largeRepo ofsTargetHash |> Option.isSome) "OFS_DELTA target unreadable via PackStore"
        git largeRepo.GitDir ["fsck"; "--full"; "--no-reflogs"] |> ignore
    finally
        if Directory.Exists root then Directory.Delete(root, true)
