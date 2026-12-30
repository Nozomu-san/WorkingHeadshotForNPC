namespace WorkingHeadshotForNPC.Source

open System
open System.Collections.Generic
open System.Numerics
open System.Reflection
open System.Runtime.CompilerServices
open Alloc8orStandardNatives.Source
open LowLevelEvents.Source
open StandardGameOperations.Source

[<RequireQualifiedAccess>]
module internal Warmup =
    let private flags =
        BindingFlags.Static ||| BindingFlags.Instance ||| BindingFlags.Public ||| BindingFlags.NonPublic ||| BindingFlags.DeclaredOnly

    let prepareMethods () =
        for ``type`` in Assembly.GetExecutingAssembly().GetTypes() do
            if not ``type``.ContainsGenericParameters then
                for method in ``type``.GetMethods(flags) do
                    if not method.IsAbstract && not method.ContainsGenericParameters then
                        RuntimeHelpers.PrepareMethod(method.MethodHandle)

    let gameReads (game: IStandardGameOperations) : (Ped -> unit) list =
        [ fun ped -> game.Peds.IsTaskActive(ped, 290) |> ignore
          fun ped ->
              let mutable target = Ped(0)
              game.Combat.TryGetTarget(ped, &target) |> ignore
          fun ped -> game.Combat.IsFacingTarget(ped, ped, 1.0f) |> ignore
          fun ped ->
              let mutable gun = Vector3.Zero
              if game.Ballistics.TryGetGunPosition(ped, &gun) then
                  game.Ballistics.IsPathBlocked(gun, gun + Vector3.UnitZ, false) |> ignore
          fun ped ->
              let mutable head = Vector3.Zero
              game.Ballistics.TryGetPedBonePosition(ped, BoneTag.Head, &head) |> ignore
          fun ped -> game.Weapons.GetDamageType(game.Weapons.GetSelectedWeapon(ped)) |> ignore
          fun ped ->
              let mutable range = 0.0f
              game.Weapons.TryGetCurrentMaximumRange(ped, &range) |> ignore
          fun ped -> game.Weapons.IsWeaponInHand(ped) |> ignore
          fun ped -> game.Weapons.IsReadyToShoot(ped) |> ignore
          fun ped -> game.Peds.IsReloading(ped) |> ignore
          fun ped -> game.Peds.IsInControl(ped) |> ignore ]

[<Sealed>]
type internal PedHeadAimRuntime(
    game: IStandardGameOperations,
    timeline: IShotTimeline,
    configuration: HeadshotConfiguration,
    log: HeadshotLog) =

    let playerInterval = TimeSpan.FromMilliseconds 250.0
    let brawlDelay = TimeSpan.FromMilliseconds 500.0
    let updates = new LowLevelEventDemand<ShotUpdate>(timeline.SubscribeShots(2048))
    let damage = new HeadshotDamage(game, timeline, configuration, log.Message)
    let report = HeadshotReport(game, log.Message)
    let headAim = HeadAim(game, configuration.HeadTargetRatio)
    let aimAgain (shooter: Ped) (target: Ped) cause =
        if headAim.IsUsingGun shooter && headAim.TryMove(shooter, target) then
            report.Moved(shooter.Value, target.Value, cause)
    let longRange = LongRangeFire(game, configuration.WeaponsWithoutMaxRange, aimAgain, (fun shooter target -> headAim.IsMoved(shooter, target.Value)), log.Message)
    let threats = Dictionary<int, int>()
    let mutable nextPlayerCheckAt = TimeSpan.Zero
    let mutable livingPlayer = 0
    let mutable started = false
    let mutable brawl: struct (TimeSpan * single * uint32 * single) voption = ValueNone
    let mutable warmups = Warmup.gameReads game

    let isFighting (shooter: Ped) opponent =
        opponent <> 0 && opponent <> shooter.Value &&
        StandardNatives.IS_PED_IN_COMBAT(
            Alloc8orStandardNatives.Source.Ped(shooter.Value),
            Alloc8orStandardNatives.Source.Ped(opponent))

    let findTarget (shooter: Ped) =
        let mutable target = Ped(0)
        if game.Combat.TryGetTarget(shooter, &target) then
            target
        else
            let threat = match threats.TryGetValue(shooter.Value) with | true, person -> person | _ -> 0
            if isFighting shooter threat then Ped(threat)
            elif isFighting shooter livingPlayer then Ped(livingPlayer)
            else Ped(0)

    let move handle named isUsingGun cause now =
        let shooter = Ped(handle)
        if named <> 0 && named <> handle then threats[handle] <- named
        if handle = 0 || handle = livingPlayer || not (game.Peds.IsLivingHuman(shooter)) then ()
        elif not (game.Peds.IsInControl(shooter)) then
            let target = if named <> 0 && named <> handle then Ped(named) else findTarget shooter
            if configuration.AllowAlternativeFirepower && target.Value <> 0 && game.Peds.IsLivingHuman(target) then
                longRange.Engage(shooter, target)
        elif not isUsingGun && (headAim.IsMoved(shooter, named) || not (headAim.IsUsingGun shooter)) then
            if configuration.AllowAlternativeFirepower then
                let target =
                    match findTarget shooter with
                    | found when found.Value <> 0 -> found
                    | _ -> match threats.TryGetValue(handle) with | true, person -> Ped(person) | _ -> Ped(0)
                if target.Value <> 0 && target.Value <> handle && game.Peds.IsLivingHuman(target) then
                    longRange.EngageFar(shooter, target)
        else
            if configuration.AllowAlternativeFirepower then longRange.Extend shooter
            let target = if named <> 0 && named <> handle then Ped(named) else findTarget shooter
            if target.Value <> 0 && game.Entities.IsValid(target) && headAim.TryMove(shooter, target) then
                damage.Apply now
                report.Moved(handle, target.Value, cause)
                if configuration.AllowAlternativeFirepower then longRange.Engage(shooter, target)

    let provoke person attacker cause now =
        if person <> 0 && person <> livingPlayer then
            if attacker <> 0 then threats[person] <- attacker
            move person 0 false cause now

    let observe (update: ShotUpdate) now =
        log.Update update
        match update.Stage with
        | ShotStage.GunTaskStarted -> move update.ShooterHandle 0 true "it starts to use its gun" now
        | ShotStage.Drawn ->
            move update.ShooterHandle 0 false "it shows its gun or answers a threat" now
            let shooter = Ped(update.ShooterHandle)
            if configuration.AllowAlternativeFirepower && shooter.Value <> 0 && shooter.Value <> livingPlayer &&
               game.Peds.IsLivingHuman(shooter) then
                longRange.Drawn shooter
        | ShotStage.Fired ->
            longRange.Fired(update.ShooterHandle, update.WeaponHash)
            if configuration.LogEnabled && update.ShooterHandle <> livingPlayer then report.Fired update.ShooterHandle
            move update.ShooterHandle 0 true "it fired" now
        | ShotStage.Aimed ->
            move update.ShooterHandle update.VictimHandle false "it aims" now
            provoke update.VictimHandle update.ShooterHandle "it was aimed at" now
        | ShotStage.Impact ->
            if configuration.LogEnabled && not (isNull update.Shot) && update.ShooterHandle <> livingPlayer then
                report.Landed(update.ShooterHandle, update.Position, update.Shot)
        | ShotStage.NearMiss ->
            if not (headAim.IsMoved(Ped(update.ShooterHandle), 0)) && isFighting (Ped(update.ShooterHandle)) update.VictimHandle then
                move update.ShooterHandle update.VictimHandle false "its bullet passed its target" now
            provoke update.VictimHandle update.ShooterHandle "a bullet passed it" now
        | ShotStage.Damaged ->
            let victim = Ped(update.VictimHandle)
            let bone =
                if (configuration.LogEnabled || damage.IsAftermath) && victim.Value <> 0 && not (isNull update.Hit) then
                    update.Hit.ReadBone(fun () ->
                        let mutable bone = 0us
                        if game.Peds.TryConsumeLastDamageBone(victim, &bone) then bone else 0us)
                else 0us
            if bone <> 0us && not (isNull update.Shot) && update.ShooterHandle <> livingPlayer then
                if configuration.LogEnabled then
                    report.Damaged(update.ShooterHandle, update.VictimHandle, update.VictimHandle = livingPlayer, update.Shot, bone)
                if bone = BoneTag.Head then damage.HeadHit(Ped(update.ShooterHandle), victim, update.WeaponHash, update.Shot)
            provoke update.VictimHandle update.ShooterHandle "it was hit" now
        | _ -> ()

    let watchPlayer now =
        if now >= nextPlayerCheckAt then
            nextPlayerCheckAt <- now + playerInterval
            let player = game.Peds.GetPlayerPed()
            let living = if game.Peds.IsLivingHuman(player) then player.Value else 0
            if living <> livingPlayer then
                livingPlayer <- living
                if living <> 0 then
                    damage.PlayerReturned now
                    log.Message $"The player is ready: {living}. {damage.Describe}."
        damage.Advance now

    let attack (shooter: Ped) (target: Ped) =
        threats[shooter.Value] <- target.Value
        Combat.start shooter target
        if configuration.AllowAlternativeFirepower then longRange.EngageFar(shooter, target)

    let startBrawl radius weapon apart =
        let center = game.Entities.GetPosition(game.Peds.GetPlayerPed())
        let people =
            game.Peds.CapturePopulation().Peds.ToArray()
            |> Array.filter (fun ped -> ped.Value <> livingPlayer && game.Peds.IsLivingHuman(ped))
            |> Array.map (fun ped -> ped, game.Entities.GetPosition(ped))
            |> Array.filter (fun (_, position) -> Vector3.Distance(position, center) <= radius)
        if people.Length < 2 then
            log.Message $"StartBrawl: fewer than two people are within {radius:F0} m."
        else
            let pairs =
                [| for shooter, position in people do
                       let others =
                           people
                           |> Array.filter (fun (other, away) ->
                               other.Value <> shooter.Value && Vector3.Distance(position, away) >= apart)
                       if others.Length <> 0 then
                           shooter, others |> Array.minBy (fun (_, away) -> Vector3.DistanceSquared(position, away)) |> fst |]
            for shooter, target in pairs do
                let ped = Alloc8orStandardNatives.Source.Ped(shooter.Value)
                StandardNatives.GIVE_WEAPON_TO_PED(ped, weapon, 500, false, true)
                StandardNatives.SET_PED_COMBAT_ATTRIBUTES(ped, 46, true)
                StandardNatives.SET_PED_FLEE_ATTRIBUTES(ped, 0, false)
                attack shooter target
            log.Message $"StartBrawl: {pairs.Length} of {people.Length} people are fighting, at least {apart:F0} m apart."

    let warmUp () =
        match warmups with
        | read :: rest when livingPlayer <> 0 ->
            warmups <- rest
            read (Ped(livingPlayer))
        | _ -> ()

    let reportWhiteList () =
        for KeyValue(weapon, name) in configuration.WeaponsWithoutMaxRange do
            log.Message(
                if StandardNatives.IS_WEAPON_VALID(weapon) then $"{name} (0x{weapon:X8}) ignores its maximum range."
                else $"{name} is not a weapon of this game, it is not used.")

    let requireLiving (ped: Ped) =
        if not (game.Peds.IsLivingHuman(ped)) then invalidOp $"{ped.Value} is not a living person."

    member _.Advance(now: TimeSpan) =
        if not started then
            started <- true
            damage.Apply now
            reportWhiteList ()
        watchPlayer now
        warmUp ()
        let mutable update = Unchecked.defaultof<ShotUpdate>
        while updates.TryRead(&update) do observe update now
        longRange.Advance now
        match brawl with
        | ValueSome struct (at, radius, weapon, apart) when now >= at ->
            brawl <- ValueNone
            startBrawl radius weapon apart
        | _ -> ()

    member _.AttackHead(shooter: Ped, target: Ped) =
        requireLiving shooter
        requireLiving target
        if shooter.Value = target.Value || shooter.Value = livingPlayer then invalidOp "The shooter must be an NPC other than the target."
        attack shooter target
        $"{shooter.Value} attacks {target.Value}. Its aim moves to the head when it uses its gun."

    member _.Report = String.Join("\n", report.Summary, damage.Summary, longRange.Summary)

    member _.StartBrawl(radius: single, weapon: uint32, apart: single, now: TimeSpan) =
        if not (StandardNatives.IS_WEAPON_VALID(weapon)) then invalidOp "Unknown weapon."
        game.Peds.CapturePopulation() |> ignore
        brawl <- ValueSome(struct (now + brawlDelay, radius, weapon, apart))
        $"The people within {radius:F0} m get a gun and fight. Type HeadshotReport to see the result."

    member _.FireAtHead(shooter: Ped, target: Ped) =
        if not configuration.AllowAlternativeFirepower then invalidOp "AllowAlternativeFirepower is false."
        requireLiving shooter
        requireLiving target
        longRange.FireOnce(shooter, target)
        $"{shooter.Value} fires at the head of {target.Value}."

    member _.Stop() =
        updates.Dispose()
        try
            report.Write()
            longRange.Reset()
            headAim.Reset()
        finally
            (damage :> IDisposable).Dispose()