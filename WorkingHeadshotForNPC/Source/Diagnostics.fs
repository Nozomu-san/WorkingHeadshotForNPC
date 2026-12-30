namespace WorkingHeadshotForNPC.Source

open System
open System.Collections.Generic
open System.Numerics
open CommunityScriptHookVDotNetCore.Source
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type internal HeadshotLog(path: string, enabled: bool) =
    let log = if enabled then Some(RuntimeFileLog.Open("WorkingHeadshotForNPC", path, true)) else None

    let write (text: string) =
        log |> Option.iter (fun value -> value.Publish(RuntimeFileLogLevel.Information, text) |> ignore)

    member _.Message(text: string) = write text

    member _.Update(update: ShotUpdate) =
        if enabled then
            match update.Stage with
            | ShotStage.Fired ->
                write $"{update.ShooterHandle} fired 0x{update.WeaponHash:X8} at {update.VictimHandle}."
            | ShotStage.GunTaskStarted -> write $"{update.ShooterHandle} starts to use its gun."
            | ShotStage.Drawn -> write $"{update.EventName}: {update.ShooterHandle}, {update.VictimHandle}."
            | ShotStage.Aimed -> write $"{update.ShooterHandle} aims at {update.VictimHandle}."
            | ShotStage.NearMiss -> write $"A bullet of {update.ShooterHandle} passed {update.VictimHandle}."
            | ShotStage.Damaged when not (isNull update.Shot) ->
                write $"{update.VictimHandle} was hit by {update.ShooterHandle}: 0x{update.WeaponHash:X8}."
            | _ -> ()

    interface IDisposable with
        member _.Dispose() = log |> Option.iter (fun value -> value.Dispose())

[<Sealed>]
type private ShooterRecord(target: int) =
    member val Target = target with get, set
    member val Moves = 0 with get, set
    member val BulletsSinceMove = 0 with get, set

[<Sealed>]
type private HitCount() =
    member val Hits = 0 with get, set
    member val Heads = 0 with get, set

[<Sealed>]
type internal HeadshotReport(game: IStandardGameOperations, log: string -> unit) =
    let moved = Dictionary<int, ShooterRecord>()
    let shooters = HashSet<int>()
    let misses = Dictionary<string, int>()
    let same, other, unmoved = HitCount(), HitCount(), HitCount()
    let player, people = HitCount(), HitCount()
    let near, far = HitCount(), HitCount()
    let mutable movedInTime = 0
    let mutable lastHit: struct (obj * int) = struct (null, 0)
    let mutable lastLanded: obj = null

    let nameBone bone =
        match int bone with
        | 31086 -> "head"
        | 39317 -> "neck"
        | 24816 | 24817 | 24818 | 57597 -> "chest"
        | 11816 | 23553 -> "belly"
        | 45509 | 61163 | 18905 | 40269 | 28252 | 57005 | 64729 | 10706 -> "arm"
        | 58271 | 63931 | 14201 | 51826 | 36864 | 52301 -> "leg"
        | other -> $"bone {other}"

    let place shooter =
        if game.Peds.GetCurrentVehicle(Ped(shooter)).Value <> 0 then "in a vehicle" else "on foot"

    let distance shooter target =
        Vector3.Distance(game.Entities.GetPosition(Ped(shooter)), game.Entities.GetPosition(Ped(target)))

    let count (group: HitCount) isHead =
        group.Hits <- group.Hits + 1
        if isHead then group.Heads <- group.Heads + 1

    member _.Moved(shooter: int, target: int, cause: string) =
        let isKnown, known = moved.TryGetValue(shooter)
        let person = if isKnown then known else ShooterRecord(target)
        let isNewTarget = not isKnown || person.Target <> target
        moved[shooter] <- person
        person.Target <- target
        person.Moves <- person.Moves + 1
        person.BulletsSinceMove <- 0
        if isNewTarget then log $"{shooter}, {place shooter}: aim moved to the head of {target} ({cause})."

    member _.Fired(shooter: int) =
        let isMoved, person = moved.TryGetValue(shooter)
        if isMoved then person.BulletsSinceMove <- person.BulletsSinceMove + 1
        if shooters.Add(shooter) then
            if isMoved then movedInTime <- movedInTime + 1
            else log $"{shooter}, {place shooter}: fired its first bullet before its aim was moved."

    member _.Landed(shooter: int, position: Vector3, shot: obj) =
        match moved.TryGetValue(shooter) with
        | true, person when not (obj.ReferenceEquals(lastLanded, shot)) ->
            lastLanded <- shot
            let mutable head = Vector3.Zero
            if game.Ballistics.TryGetPedBonePosition(Ped(person.Target), BoneTag.Head, &head) then
                log $"{shooter}: the bullet landed {Vector3.Distance(position, head):F2} m from the head of {person.Target}, fired from {distance shooter person.Target:F0} m."
        | _ -> ()

    member _.Damaged(shooter: int, victim: int, isPlayer: bool, shot: obj, bone: uint16) =
        let struct (knownShot, knownVictim) = lastHit
        let isSameShot = obj.ReferenceEquals(knownShot, shot) && knownVictim = victim
        if not isSameShot then
            lastHit <- struct (shot, victim)
            let isHead = bone = BoneTag.Head
            let detail =
                match moved.TryGetValue(shooter) with
                | true, person when person.Target = victim ->
                    count same isHead
                    $"bullet {person.BulletsSinceMove} after move {person.Moves}, the same target"
                | true, person ->
                    count other isHead
                    $"bullet {person.BulletsSinceMove} after move {person.Moves}, another target"
                | _ ->
                    count unmoved isHead
                    "the aim was not moved"
            count (if isPlayer then player else people) isHead
            let away = distance shooter victim
            count (if away > GameValues.NormalFiringRange then far else near) isHead
            let name = nameBone bone
            log $"{shooter}, {place shooter}, hit {victim} in the {name} from {away:F0} m: {detail}."
            if not isHead then
                misses[name] <- (match misses.TryGetValue(name) with | true, count -> count + 1 | _ -> 1)

    member _.Summary =
        let hits = player.Hits + people.Hits
        let heads = player.Heads + people.Heads
        let share = if hits = 0 then 0 else heads * 100 / hits
        let lines =
            [ $"Head {heads} of {hits} hits ({share}%%)."
              $"The player: head {player.Heads} of {player.Hits}. Other people: head {people.Heads} of {people.Hits}."
              $"Up to {GameValues.NormalFiringRange:F0} m: head {near.Heads} of {near.Hits}. Beyond {GameValues.NormalFiringRange:F0} m: head {far.Heads} of {far.Hits}."
              $"Aim moved, the same target: head {same.Heads} of {same.Hits}."
              $"Aim moved, another target: head {other.Heads} of {other.Hits}."
              $"Aim not moved: head {unmoved.Heads} of {unmoved.Hits}."
              $"Aim moved before the first bullet: {movedInTime} of {shooters.Count} shooters." ]
        let others = misses |> Seq.sortByDescending _.Value |> Seq.map (fun pair -> $"{pair.Value} x {pair.Key}")
        String.Join("\n", Seq.append lines others)

    member this.Write() =
        if player.Hits + people.Hits <> 0 then log (this.Summary.Replace("\n", " | "))