namespace PedHeadAim.Source

open System
open System.Collections.Generic
open System.Diagnostics
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type internal ShotLedger() =
    let maximumPendingShotsPerShooter = 32
    let shotLifetime = Math.Max(1L, Stopwatch.Frequency * 2L)
    let pendingByShooter = Dictionary<int, ResizeArray<ShotToken>>()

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
                  Target = target
                  TargetAddress = targetAddress
                  HeadDamageSettled = false })
            trimBucket bucket

    member _.TryClaim(event: EntityDamageEvent) =
        match pendingByShooter.TryGetValue(event.CulpritHandle) with
        | false, _ ->
            None
        | true, bucket ->
            let mutable index = bucket.Count - 1
            let mutable claimed: ShotToken option = None

            while index >= 0 && Option.isNone claimed do
                let shot = bucket[index]

                let age =
                    event.PerformanceCounter - shot.PerformanceCounter

                if not shot.HeadDamageSettled &&
                   shot.ShooterAddress = event.CulpritAddress &&
                   shot.Sequence <= event.Sequence &&
                   age >= 0L &&
                   age <= shotLifetime then
                    shot.HeadDamageSettled <- true
                    claimed <- Some shot

                index <- index - 1

            claimed

    member _.Clear() =
        pendingByShooter.Clear()