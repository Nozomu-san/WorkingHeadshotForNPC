namespace PedHeadAim.Source

open System
open System.Collections.Generic
open System.Diagnostics
open System.Numerics
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type internal ShotLedger() =
    let maximumPendingShotsPerShooter = 32
    let pendingByShooter = Dictionary<int, ResizeArray<ShotToken>>()
    let latestMeleeByEntity = Dictionary<int, uint64>()

    let getBucket shooterHandle =
        match pendingByShooter.TryGetValue(shooterHandle) with
        | true, bucket -> bucket
        | _ ->
            let bucket = ResizeArray<ShotToken>()
            pendingByShooter.Add(shooterHandle, bucket)
            bucket

    let trimBucket (bucket: ResizeArray<ShotToken>) =
        while bucket.Count > maximumPendingShotsPerShooter do
            bucket.RemoveAt(0)

    let targetMatches (shot: ShotToken) (event: EntityDamageEvent) =
        let handleMatches =
            match shot.Target with
            | Some target -> target.Value = event.VictimHandle
            | None -> true

        let addressMatches =
            match shot.TargetAddress with
            | Some address when address <> 0UL && event.VictimAddress <> 0UL ->
                address = event.VictimAddress
            | _ -> true

        handleMatches && addressMatches

    let weaponMatchesDamage (shot: ShotToken) (event: EntityDamageEvent) =
        shot.WeaponHash <> 0u &&
        event.WeaponHash <> 0u &&
        shot.WeaponHash = event.WeaponHash

    let weaponMatchesImpact (shot: ShotToken) (event: BulletImpactEvent) =
        shot.WeaponHash <> 0u &&
        event.WeaponHash <> 0u &&
        shot.WeaponHash = event.WeaponHash

    let impactMatchWindowTicks =
        max 1L (Stopwatch.Frequency / 4L)

    let maximumSourceSeparation = 2.0f
    let maximumSourceSeparationSquared =
        maximumSourceSeparation * maximumSourceSeparation

    let timingMatches (shot: ShotToken) (event: BulletImpactEvent) =
        let delta = event.PerformanceCounter - shot.PerformanceCounter
        delta >= 0L && delta <= impactMatchWindowTicks

    let sourceMatches (shot: ShotToken) (event: BulletImpactEvent) =
        let distanceSquared =
            Vector3.DistanceSquared(shot.SourcePosition, event.SourcePosition)

        Single.IsFinite(distanceSquared) &&
        distanceSquared <= maximumSourceSeparationSquared

    let crossedMeleeBoundary (shot: ShotToken) (event: EntityDamageEvent) =
        match shot.ImpactSequence, latestMeleeByEntity.TryGetValue(event.CulpritHandle) with
        | Some impactSequence, (true, meleeSequence) ->
            meleeSequence > impactSequence && meleeSequence <= event.Sequence
        | _ -> false

    member _.Observe(
        event: GunShotEvent,
        relation: AimRelation option,
        fallbackTarget: Ped option) =
        if event.ShooterHandle <> 0 && event.ShooterAddress <> 0UL then
            let target, targetAddress =
                match relation with
                | Some value
                    when value.Shooter.Value = event.ShooterHandle &&
                         value.ShooterAddress = event.ShooterAddress ->
                    let address =
                        if value.TargetAddress <> 0UL then
                            Some value.TargetAddress
                        else
                            None

                    Some value.Target, address
                | _ ->
                    fallbackTarget, None

            let bucket = getBucket event.ShooterHandle
            bucket.Add(
                { Sequence = event.Sequence
                  PerformanceCounter = event.PerformanceCounter
                  Shooter = Ped(event.ShooterHandle)
                  ShooterAddress = event.ShooterAddress
                  WeaponHash = event.WeaponHash
                  SourcePosition = event.SourcePosition
                  Target = target
                  TargetAddress = targetAddress
                  ImpactSequence = None
                  ImpactPosition = None
                  HeadDamageSettled = false })
            trimBucket bucket

    member _.ObserveImpact(event: BulletImpactEvent) =
        match pendingByShooter.TryGetValue(event.ShooterHandle) with
        | false, _ ->
            false
        | true, bucket ->
            let mutable index = bucket.Count - 1
            let mutable matched = false

            while index >= 0 && not matched do
                let shot = bucket[index]

                if Option.isNone shot.ImpactSequence &&
                   shot.ShooterAddress = event.ShooterAddress &&
                   shot.Sequence <= event.Sequence &&
                   weaponMatchesImpact shot event &&
                   timingMatches shot event &&
                   sourceMatches shot event then
                    shot.ImpactSequence <- Some event.Sequence
                    shot.ImpactPosition <- Some event.ImpactPosition
                    matched <- true

                index <- index - 1

            matched

    member _.ObserveMelee(event: MeleeActionEvent) =
        if event.RelatedEntityHandle <> 0 then
            latestMeleeByEntity[event.RelatedEntityHandle] <- event.Sequence

    member _.TryClaim(event: EntityDamageEvent) =
        match pendingByShooter.TryGetValue(event.CulpritHandle) with
        | false, _ ->
            None
        | true, bucket ->
            let mutable index = bucket.Count - 1
            let mutable claimed: ShotToken option = None

            while index >= 0 && Option.isNone claimed do
                let shot = bucket[index]
                let hasImpactBeforeDamage =
                    match shot.ImpactSequence with
                    | Some impactSequence -> impactSequence <= event.Sequence
                    | None -> false

                if not shot.HeadDamageSettled &&
                   shot.ShooterAddress = event.CulpritAddress &&
                   shot.Sequence <= event.Sequence &&
                   hasImpactBeforeDamage &&
                   not (crossedMeleeBoundary shot event) &&
                   targetMatches shot event &&
                   weaponMatchesDamage shot event then
                    shot.HeadDamageSettled <- true
                    claimed <- Some shot

                index <- index - 1

            claimed

    member _.Remove(shooter: Ped) =
        pendingByShooter.Remove(shooter.Value) |> ignore
        latestMeleeByEntity.Remove(shooter.Value) |> ignore

    member _.Clear() =
        pendingByShooter.Clear()
        latestMeleeByEntity.Clear()