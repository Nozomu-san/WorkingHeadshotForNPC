namespace WorkingHeadshotForNPC.Source

open System
open System.Collections.Generic
open System.Numerics
open Alloc8orStandardNatives.Source
open StandardGameOperations.Source

[<RequireQualifiedAccess>]
module internal Combat =
    let start (shooter: Ped) (target: Ped) =
        StandardNatives.TASK_COMBAT_PED(
            Alloc8orStandardNatives.Source.Ped(shooter.Value),
            Alloc8orStandardNatives.Source.Ped(target.Value),
            0,
            16)

[<Sealed>]
type private Duel(target: Ped, startedAt: TimeSpan) =
    member val Target = target with get, set
    member val CheckAt = startedAt with get, set
    member val LastShotAt = TimeSpan.MinValue with get, set
    member val LastFightAt = startedAt with get, set
    member val HasFought = false with get, set
    member val Weapon = 0u with get, set
    member val Reach = 0.0f with get, set
    member val Pace = TimeSpan.Zero with get, set
    member val Magazine = 0 with get, set
    member val OwnShots = 0 with get, set
    member val GameShots = 0 with get, set
    member val Returned = 0 with get, set
    member val GameShotAt: TimeSpan voption = ValueNone with get, set
    member val IsAsked = true with get, set
    member val AskedAt = startedAt with get, set
    member val ReloadAt: TimeSpan voption = ValueNone with get, set
    member val PulledAt: TimeSpan voption = ValueNone with get, set
    member val Unanswered = 0 with get, set
    member val IsDown = false with get, set
    member val IsFar = false with get, set
    member val WasNear = false with get, set
    member val WentFarAt: TimeSpan voption = ValueNone with get, set
    member val Note = "" with get, set

    member this.StartOver() =
        this.ReloadAt <- ValueNone
        this.ForgetPulls()
        this.StartMagazine()
        this.Note <- ""

    member this.StartMagazine() =
        this.OwnShots <- 0
        this.GameShots <- 0
        this.Returned <- 0
        this.GameShotAt <- ValueNone

    member this.ForgetPulls() =
        this.PulledAt <- ValueNone
        this.Unanswered <- 0

[<Sealed>]
type internal LongRangeFire(game: IStandardGameOperations, withoutMaxRange: Map<uint32, string>, aim: Ped -> Ped -> string -> unit, isAimed: Ped -> Ped -> bool, report: string -> unit) =
    let shootingDistance = 2
    let neverLoseTarget = 1
    let searchForTarget = 2
    let checkInterval = TimeSpan.FromMilliseconds 500.0
    let reloadsByItself = TimeSpan.FromSeconds 1.0
    let gunAnswers = TimeSpan.FromMilliseconds 250.0
    let reloadInterval = TimeSpan.FromMilliseconds 100.0
    let reloadTime = TimeSpan.FromSeconds 4.0
    let largestTurn = 45.0f
    let gunLength = 1.0f
    let headSize = 0.3f
    let mostBulletsLeft = 9
    let memory = TimeSpan.FromSeconds 5.0
    let extended = Dictionary<int, struct (uint32 * single * single)>()
    let duels = Dictionary<int, Duel>()
    let mutable clock = TimeSpan.Zero
    let mutable justFired = 0
    let mutable pulls = 0
    let mutable gunShots = 0
    let mutable gameShots = 0
    let mutable returned = 0
    let mutable mostAtOnce = 0
    let mutable asked = 0
    let mutable readings = 0

    let toNative (ped: Ped) = Alloc8orStandardNatives.Source.Ped(ped.Value)

    let distance (shooter: Ped) (target: Ped) =
        Vector3.Distance(game.Entities.GetPosition(shooter), game.Entities.GetPosition(target))

    let readReach (shooter: Ped) =
        let mutable range = 0.0f
        let weapon = game.Weapons.GetSelectedWeapon(shooter)
        let damageType = if weapon = 0u then 0 else game.Weapons.GetDamageType(weapon)
        if damageType > GameValues.MeleeDamageType && withoutMaxRange.ContainsKey(weapon) then
            struct (weapon, GameValues.RangeWithoutLimit)
        elif damageType = GameValues.BulletDamageType && game.Weapons.TryGetCurrentMaximumRange(shooter, &range) then
            struct (weapon, max 0.0f (range - 1.0f))
        else struct (0u, 0.0f)

    let restore (shooter: Ped) distance =
        StandardNatives.SET_COMBAT_FLOAT(toNative shooter, shootingDistance, distance)
        StandardNatives.SET_PED_SEEING_RANGE(toNative shooter, GameValues.NormalSeeingRange)

    let extend (shooter: Ped) weapon reach =
        let isKnown, struct (knownWeapon, knownReach, original) = extended.TryGetValue(shooter.Value)
        if reach <= 0.0f then
            if isKnown then
                extended.Remove(shooter.Value) |> ignore
                restore shooter original
        elif not isKnown || knownWeapon <> weapon || knownReach <> reach then
            let normal = if isKnown then original else StandardNatives.GET_COMBAT_FLOAT(toNative shooter, shootingDistance)
            extended[shooter.Value] <- struct (weapon, reach, normal)
            StandardNatives.SET_COMBAT_FLOAT(toNative shooter, shootingDistance, max reach normal)
            if reach > GameValues.NormalSeeingRange then StandardNatives.SET_PED_SEEING_RANGE(toNative shooter, reach)
            report (
                if withoutMaxRange.ContainsKey(weapon) then $"{shooter.Value} may fire 0x{weapon:X8} from any distance, it is on the white list."
                else $"{shooter.Value} may fire 0x{weapon:X8} from up to {reach:F0} m.")

    let setFar (shooter: Ped) (duel: Duel) isFar away =
        if duel.IsFar <> isFar then
            duel.IsFar <- isFar
            StandardNatives.SET_PED_TARGET_LOSS_RESPONSE(toNative shooter, (if isFar then neverLoseTarget else searchForTarget))
            if isFar then
                if duel.WasNear then duel.WentFarAt <- ValueSome clock
                report $"{shooter.Value}: {duel.Target.Value} is {away:F0} m away. The long range path takes over."
            else
                duel.StartOver()
                report $"{shooter.Value}: {duel.Target.Value} is {away:F0} m away. The long range path stops, the game fires by itself."
                aim shooter duel.Target "it came closer"
        if not isFar then
            duel.WasNear <- true
            duel.WentFarAt <- ValueNone

    let note (shooter: Ped) (duel: Duel) text =
        if duel.Note <> text then
            duel.Note <- text
            if text <> "" then report $"{shooter.Value} does not fire at {duel.Target.Value}: {text}."

    let readGun (shooter: Ped) (duel: Duel) weapon =
        let mutable seconds = 0.0f
        let pace = if game.Weapons.TryGetTimeBetweenShots(weapon, &seconds) then TimeSpan.FromSeconds(float seconds) else checkInterval
        duel.Weapon <- weapon
        duel.Pace <- pace
        duel.Magazine <- game.Weapons.GetMaxAmmoInClip(shooter, weapon)
        report $"{shooter.Value} uses 0x{weapon:X8}: every {pace.TotalSeconds:F3} s, {60.0 / pace.TotalSeconds:F0} bullets per minute, {duel.Magazine} in the magazine."

    let dueAt (duel: Duel) =
        if duel.LastShotAt = TimeSpan.MinValue then clock else duel.LastShotAt + duel.Pace

    let isShared (duel: Duel) =
        match duel.GameShotAt with
        | ValueSome at -> clock - at < duel.Pace + gunAnswers
        | ValueNone -> false

    let returnBullets (shooter: Ped) (duel: Duel) ammo =
        let owed = min duel.GameShots duel.OwnShots - duel.Returned
        let added = min owed (duel.Magazine - ammo)
        if added > 0 && ammo <= max 1 (min mostBulletsLeft (duel.Magazine / 4)) then
            StandardNatives.ADD_AMMO_TO_PED(toNative shooter, duel.Weapon, added)
            StandardNatives.SET_AMMO_IN_CLIP(toNative shooter, duel.Weapon, ammo + added) |> ignore
            duel.Returned <- duel.Returned + added
            returned <- returned + added
            report $"{shooter.Value} gets back {added} bullets with {ammo} left: the game fired {duel.GameShots}, the long range path {duel.OwnShots}."
            ammo + added
        else ammo

    let checkSoon (duel: Duel) at = duel.CheckAt <- min duel.CheckAt at

    let tryFindHead (target: Ped) =
        let mutable head = Vector3.Zero
        if game.Ballistics.TryGetPedBonePosition(target, BoneTag.Head, &head) then ValueSome head else ValueNone

    let isWayClear (shooter: Ped) (head: Vector3) =
        let mutable gun = Vector3.Zero
        game.Ballistics.TryGetGunPosition(shooter, &gun) &&
        (let direction = Vector3.Normalize(head - gun)
         not (game.Ballistics.IsPathBlocked(gun + direction * gunLength, head - direction * headSize, false)))

    let isFacing (shooter: Ped) (target: Ped) =
        game.Peds.GetCurrentVehicle(shooter).Value <> 0 || game.Combat.IsFacingTarget(shooter, target, largestTurn)

    let pullTrigger (shooter: Ped) (duel: Duel) head away =
        if game.Ballistics.TryFireAt(shooter, head) then
            pulls <- pulls + 1
            if ValueOption.isNone duel.PulledAt then duel.PulledAt <- ValueSome clock
            duel.Unanswered <- duel.Unanswered + 1
            duel.LastShotAt <- clock
            report $"{shooter.Value} pulls the trigger at the head of {duel.Target.Value} from {away:F0} m."

    let isLoaded (shooter: Ped) (duel: Duel) =
        let mutable ammo = 0
        if game.Peds.IsReloading(shooter) then
            duel.LastShotAt <- TimeSpan.MinValue
            duel.ReloadAt <- ValueNone
            duel.StartMagazine()
            checkSoon duel (clock + reloadInterval)
            note shooter duel "it reloads"
            false
        elif not (game.Weapons.TryGetAmmoInClip(shooter, duel.Weapon, &ammo)) || returnBullets shooter duel ammo > 0 then
            duel.ReloadAt <- ValueNone
            true
        else
            match duel.ReloadAt with
            | ValueNone -> duel.ReloadAt <- ValueSome(clock + reloadsByItself)
            | ValueSome at when clock >= at ->
                duel.ReloadAt <- ValueSome(clock + reloadTime)
                StandardNatives.MAKE_PED_RELOAD(toNative shooter) |> ignore
            | _ -> ()
            note shooter duel "the magazine is empty"
            false

    let tryFire (shooter: Ped) (duel: Duel) away =
        match tryFindHead duel.Target with
        | ValueNone -> ()
        | ValueSome head ->
            if not (isShared duel || game.Weapons.IsReadyToShoot(shooter)) then
                if duel.LastShotAt <> TimeSpan.MinValue && clock - dueAt duel < gunAnswers then checkSoon duel clock
                else note shooter duel "its gun is not ready"
            elif not (isFacing shooter duel.Target) then
                note shooter duel "it does not face its target yet"
            elif not (isWayClear shooter head) then note shooter duel "something is in the way"
            else
                note shooter duel ""
                pullTrigger shooter duel head away

    let check (shooter: Ped) (duel: Duel) =
        let target = duel.Target
        let away = distance shooter target
        let isFar = away > GameValues.NormalFiringRange
        let mustRead = duel.IsAsked || clock - duel.AskedAt < memory
        if mustRead then
            duel.IsAsked <- false
            readings <- readings + 1
            let struct (weapon, reach) = readReach shooter
            extend shooter weapon reach
            if duel.Reach > 0.0f && reach <= 0.0f then
                duel.AskedAt <- clock
                duel.Weapon <- 0u
            duel.Reach <- reach
            if weapon <> 0u && weapon <> duel.Weapon then
                if duel.Weapon <> 0u then
                    duel.StartOver()
                    duel.LastShotAt <- clock
                    duel.AskedAt <- clock
                    report $"{shooter.Value} changed its gun."
                readGun shooter duel weapon
        let reach = duel.Reach
        setFar shooter duel isFar away
        if not isFar && not (isAimed shooter target) then aim shooter target "it is in a fight"
        let isArmed = reach > 0.0f && (not (isFar || away > reach) || game.Weapons.IsWeaponInHand(shooter))
        if not isArmed then
            if isFar then
                if reach > 0.0f then duel.IsAsked <- true
                note shooter duel "it has no gun in hand"
        elif away > reach then note shooter duel $"its gun reaches {reach:F0} m"
        match duel.PulledAt with
        | ValueSome at when clock - at >= gunAnswers ->
            duel.ForgetPulls()
            duel.LastShotAt <- TimeSpan.MinValue
            report $"{shooter.Value}: its gun did not fire."
        | _ -> ()
        if isFar && isArmed && away <= reach && isLoaded shooter duel then
            if clock >= dueAt duel then tryFire shooter duel away
            match duel.PulledAt with
            | ValueSome at -> checkSoon duel (min (dueAt duel) (at + gunAnswers))
            | ValueNone when dueAt duel > clock -> checkSoon duel (dueAt duel)
            | ValueNone -> ()

    let release (handle: int) (duel: Duel) =
        let shooter = Ped(handle)
        if duel.IsFar && game.Peds.IsLivingHuman(shooter) then
            StandardNatives.SET_PED_TARGET_LOSS_RESPONSE(toNative shooter, searchForTarget)

    let setTarget (duel: Duel) (target: Ped) =
        duel.Target <- target
        duel.Note <- ""

    let advance handle (duel: Duel) =
        let shooter = Ped(handle)
        duel.CheckAt <- clock + checkInterval
        if not (game.Peds.IsLivingHuman(shooter)) then
            duels.Remove(handle) |> ignore
            release handle duel
        elif not (game.Peds.IsInControl(shooter)) then
            duel.IsDown <- true
            duel.ForgetPulls()
            duel.ReloadAt <- ValueNone
            if duel.Target.Value <> 0 && not (game.Peds.IsLivingHuman(duel.Target)) then
                duels.Remove(handle) |> ignore
            else
                duel.LastFightAt <- clock
                note shooter duel "it is not on its feet"
        else
            if duel.IsDown then
                duel.IsDown <- false
                duel.LastShotAt <- clock
                duel.LastFightAt <- clock
                duel.Note <- ""
                if duel.Target.Value <> 0 then
                    report $"{handle} is on its feet again."
                    aim shooter duel.Target "it is on its feet again"
            let mutable current = Ped(0)
            let isNamed = game.Combat.TryGetTarget(shooter, &current)
            if isNamed && current.Value <> duel.Target.Value then
                let cause = if duel.Target.Value = 0 then "it is in a fight" else "the game gave it another target"
                setTarget duel current
                aim shooter current cause
            let isLiving = game.Peds.IsLivingHuman(duel.Target)
            if isLiving && (isNamed || StandardNatives.IS_PED_IN_COMBAT(toNative shooter, toNative duel.Target)) then
                duel.HasFought <- true
                duel.LastFightAt <- clock
            elif isLiving && ValueOption.isSome duel.WentFarAt then
                duel.WentFarAt <- ValueNone
                report $"{handle} was taken away from {duel.Target.Value} in the middle of the fight. It is told to go on."
                Combat.start shooter duel.Target
            if clock - duel.LastFightAt >= memory then
                duels.Remove(handle) |> ignore
                release handle duel
                if duel.IsFar then report $"{handle} no longer fights {duel.Target.Value}."
            elif isLiving && duel.HasFought then
                check shooter duel

    member _.Extend(shooter: Ped) =
        match duels.TryGetValue(shooter.Value) with
        | true, duel when duel.Reach > 0.0f -> ()
        | _ ->
            let struct (weapon, reach) = readReach shooter
            extend shooter weapon reach

    member _.Drawn(shooter: Ped) =
        asked <- asked + 1
        match duels.TryGetValue(shooter.Value) with
        | true, duel ->
            duel.IsAsked <- true
            duel.AskedAt <- clock
            duel.CheckAt <- clock
            if duel.Target.Value = 0 then duel.LastFightAt <- clock
        | _ -> duels[shooter.Value] <- Duel(Ped(0), clock)

    member _.Engage(shooter: Ped, target: Ped) =
        match duels.TryGetValue(shooter.Value) with
        | true, duel ->
            if duel.Target.Value <> target.Value then
                setTarget duel target
                duel.CheckAt <- clock
                duel.LastFightAt <- clock
        | _ ->
            let duel = Duel(target, clock)
            if justFired = shooter.Value then duel.LastShotAt <- clock
            duels[shooter.Value] <- duel
            advance shooter.Value duel

    member this.EngageFar(shooter: Ped, target: Ped) =
        if distance shooter target > GameValues.NormalFiringRange then this.Engage(shooter, target)

    member _.Fired(shooter: int, weapon: uint32) =
        justFired <- shooter
        match duels.TryGetValue(shooter) with
        | true, duel ->
            if weapon <> 0u && duel.Weapon <> 0u && weapon <> duel.Weapon then
                duel.IsAsked <- true
                duel.CheckAt <- clock
            elif duel.Unanswered > 0 then
                duel.Unanswered <- duel.Unanswered - 1
                duel.PulledAt <- if duel.Unanswered = 0 then ValueNone else ValueSome clock
                duel.OwnShots <- duel.OwnShots + 1
                gunShots <- gunShots + 1
            elif duel.IsFar && not duel.IsDown then
                duel.GameShots <- duel.GameShots + 1
                duel.GameShotAt <- ValueSome clock
                duel.CheckAt <- clock
                gameShots <- gameShots + 1
            else duel.LastShotAt <- clock
        | _ -> ()

    member _.Advance(now: TimeSpan) =
        clock <- now
        justFired <- 0
        if duels.Count <> 0 then
            for KeyValue(handle, duel) in Seq.toArray duels do
                if now >= duel.CheckAt then advance handle duel
            mostAtOnce <- max mostAtOnce (duels.Values |> Seq.filter _.IsFar |> Seq.length)

    member _.FireOnce(shooter: Ped, target: Ped) =
        let struct (_, reach) = readReach shooter
        let away = distance shooter target
        if shooter.Value = target.Value then invalidOp "The shooter and the target are the same person."
        elif reach <= 0.0f then invalidOp $"{shooter.Value} has no gun in hand."
        elif away > reach then invalidOp $"The target is {away:F0} m away, the weapon reaches {reach:F0} m."
        elif not (game.Peds.IsInControl(shooter)) then invalidOp $"{shooter.Value} is not on its feet."
        elif not (game.Weapons.IsReadyToShoot(shooter)) then invalidOp $"The gun of {shooter.Value} is not ready."
        else
            match tryFindHead target with
            | ValueSome head -> pullTrigger shooter (Duel(target, clock)) head away
            | ValueNone -> invalidOp $"The head of {target.Value} was not found."

    member _.Summary = $"Long range path: the trigger was pulled {pulls} times, {gunShots} bullets left the gun, the game fired {gameShots} more and {returned} were given back, up to {mostAtOnce} shooters at once. {asked} events asked for a look at a gun, {readings} looks were taken."

    member _.Reset() =
        for KeyValue(handle, duel) in duels do release handle duel
        for KeyValue(handle, struct (_, _, distance)) in extended do
            let shooter = Ped(handle)
            if game.Peds.IsLivingHuman(shooter) then restore shooter distance
        duels.Clear()
        extended.Clear()