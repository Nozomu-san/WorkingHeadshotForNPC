namespace PedHeadAim.Source

open System.Collections.Generic
open System.Numerics
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type internal AimRelationStore(
    peds: IPedOperations,
    ballistics: IBallisticOperations) =

    let relations = Dictionary<int, AimRelation>()

    let isNpcShooter (ped: Ped) =
        if ped.Value = 0 || not (peds.IsLivingHuman(ped)) then
            false
        else
            let player = peds.GetPlayerPed()
            player.Value = 0 || ped.Value <> player.Value

    let removeRelation shooterHandle =
        relations.Remove(shooterHandle) |> ignore

    let observeRelation
        sequence
        performanceCounter
        shooterAddress
        (shooter: Ped)
        (target: Ped)
        targetAddress =

        let shooterAlive = peds.IsLivingHuman(shooter)
        let targetAlive = peds.IsLivingHuman(target)
        let npcShooter = shooterAlive && isNpcShooter shooter

        if shooterAddress = 0UL ||
           shooter.Value = target.Value ||
           not npcShooter ||
           not targetAlive then
            None
        else
            let previous =
                match relations.TryGetValue(shooter.Value) with
                | true, value -> Some value
                | _ -> None

            let resolvedTargetAddress =
                match previous with
                | Some value
                    when value.Target.Value = target.Value &&
                         targetAddress = 0UL ->
                    value.TargetAddress
                | _ ->
                    targetAddress

            let relation =
                { Shooter = shooter
                  ShooterAddress = shooterAddress
                  Target = target
                  TargetAddress = resolvedTargetAddress
                  TargetBone = BoneTag.Head
                  SourceSequence = sequence
                  SourcePerformanceCounter = performanceCounter }

            relations[shooter.Value] <- relation
            Some relation

    member _.Observe(event: GunAimedAtEvent) =
        observeRelation
            event.Sequence
            event.PerformanceCounter
            event.ShooterAddress
            (Ped(event.ShooterHandle))
            (Ped(event.VictimHandle))
            event.VictimAddress

    member _.ObserveThreat(event: EntityDamageEvent) =
        if event.VictimHandle = 0 ||
           event.CulpritHandle = 0 ||
           event.VictimAddress = 0UL ||
           event.CulpritAddress = 0UL ||
           event.VictimHandle = event.CulpritHandle then
            None
        else
            observeRelation
                event.Sequence
                event.PerformanceCounter
                event.VictimAddress
                (Ped(event.VictimHandle))
                (Ped(event.CulpritHandle))
                event.CulpritAddress

    member _.ObserveNearMiss(event: GunShotWhizzedByEvent) =
        if event.ShooterHandle = 0 ||
           event.VictimHandle = 0 ||
           event.ShooterAddress = 0UL ||
           event.VictimAddress = 0UL ||
           event.ShooterHandle = event.VictimHandle then
            None
        else
            observeRelation
                event.Sequence
                event.PerformanceCounter
                event.VictimAddress
                (Ped(event.VictimHandle))
                (Ped(event.ShooterHandle))
                event.ShooterAddress

    member _.ConfirmDamageTarget(event: EntityDamageEvent) =
        if event.CulpritHandle = 0 ||
           event.VictimHandle = 0 ||
           event.CulpritAddress = 0UL ||
           event.VictimAddress = 0UL then
            None
        else
            match relations.TryGetValue(event.CulpritHandle) with
            | true, relation
                when relation.ShooterAddress = event.CulpritAddress &&
                     relation.Target.Value = event.VictimHandle &&
                     peds.IsLivingHuman(relation.Shooter) &&
                     peds.IsLivingHuman(relation.Target) ->
                let updated =
                    if relation.TargetAddress = event.VictimAddress then
                        relation
                    else
                        { relation with
                            TargetAddress = event.VictimAddress
                            SourceSequence = event.Sequence
                            SourcePerformanceCounter = event.PerformanceCounter }

                relations[event.CulpritHandle] <- updated
                Some updated
            | _ ->
                None

    member _.TryRetargetHead(
        relation: AimRelation,
        chest: Vector3,
        head: Vector3) =

        if not (peds.IsLivingHuman(relation.Shooter)) ||
           not (peds.IsLivingHuman(relation.Target)) then
            None
        else
            let mutable retarget =
                Unchecked.defaultof<GunTaskRetargetMeasurement>

            if ballistics.TryRetargetActiveGunTask(
                   relation.Shooter,
                   relation.Target,
                   chest,
                   head,
                   &retarget) then
                Some retarget
            else
                None

    member _.TryGet(shooter: Ped) =
        match relations.TryGetValue(shooter.Value) with
        | true, relation
            when relation.ShooterAddress <> 0UL &&
                 peds.IsLivingHuman(relation.Shooter) &&
                 peds.IsLivingHuman(relation.Target) ->
            Some relation
        | true, _ ->
            removeRelation shooter.Value
            None
        | _ ->
            None

    member _.Remove(shooter: Ped) =
        removeRelation shooter.Value

    member _.Clear() =
        relations.Clear()