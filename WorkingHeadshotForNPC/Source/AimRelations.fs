namespace PedHeadAim.Source

open System
open System.Collections.Generic
open System.Diagnostics
open System.Numerics
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type internal AimRelationStore(
    entities: IEntityOperations,
    peds: IPedOperations,
    combat: ICombatOperations,
    ballistics: IBallisticOperations,
    weapons: IWeaponOperations) =

    let relations = Dictionary<int, AimRelation>()
    let leaseUntil = Dictionary<int, int64>()
    let weaponProfiles =
        Dictionary<int, struct (uint32 * single * int64 * int)>()
    let nextLongRangeShotAt = Dictionary<int, int64>()
    let engagementReadySince =
        Dictionary<int, struct (int * int64)>()
    let threatTargets =
        Dictionary<int, struct (int * int64)>()
    let relationLease = Math.Max(1L, Stopwatch.Frequency * 2L)
    let threatAcquireLease = Math.Max(1L, Stopwatch.Frequency * 8L)
    let engagementSettleTime =
        Math.Max(1L, Stopwatch.Frequency * 250L / 1000L)
    let longRangeThreshold = 50.0f

    let isFiniteVector (value: Vector3) =
        Single.IsFinite(value.X) &&
        Single.IsFinite(value.Y) &&
        Single.IsFinite(value.Z)

    let isNpcShooter (ped: Ped) =
        if ped.Value = 0 || not (peds.IsLivingHuman(ped)) then
            false
        else
            let player = peds.GetPlayerPed()
            player.Value = 0 || ped.Value <> player.Value

    let renewLease shooterHandle now =
        leaseUntil[shooterHandle] <- now + relationLease

    let leaseRemainingMilliseconds shooterHandle now =
        match leaseUntil.TryGetValue(shooterHandle) with
        | true, expiresAt when expiresAt > now ->
            (expiresAt - now) * 1000L / Stopwatch.Frequency
        | _ ->
            0L

    let hasLease shooterHandle now =
        leaseRemainingMilliseconds shooterHandle now > 0L

    let removeRelation shooterHandle =
        relations.Remove(shooterHandle) |> ignore
        leaseUntil.Remove(shooterHandle) |> ignore
        weaponProfiles.Remove(shooterHandle) |> ignore
        nextLongRangeShotAt.Remove(shooterHandle) |> ignore
        engagementReadySince.Remove(shooterHandle) |> ignore
        threatTargets.Remove(shooterHandle) |> ignore

    let clearSyntheticReadiness shooterHandle =
        engagementReadySince.Remove(shooterHandle) |> ignore
        nextLongRangeShotAt.Remove(shooterHandle) |> ignore

    let markThreat
        now
        (shooter: Ped)
        (target: Ped) =

        if shooter.Value <> 0 && target.Value <> 0 then
            threatTargets[shooter.Value] <-
                struct (target.Value, now + threatAcquireLease)

    let hasThreat
        now
        (shooter: Ped)
        (target: Ped) =

        match threatTargets.TryGetValue(shooter.Value) with
        | true, struct (targetHandle, expiresAt)
            when targetHandle = target.Value &&
                 expiresAt > now ->
            true
        | true, _ ->
            threatTargets.Remove(shooter.Value) |> ignore
            false
        | _ ->
            false

    let isSyntheticEngagementReady
        now
        (shooter: Ped)
        (target: Ped) =

        let authorized =
            hasThreat now shooter target ||
            combat.IsEngagedWith(shooter, target)

        let readyNow =
            authorized &&
            combat.HasClearLineOfSight(shooter, target) &&
            not (peds.IsRagdoll(shooter)) &&
            not (peds.IsGettingUp(shooter)) &&
            not (peds.IsReloading(shooter)) &&
            weapons.IsWeaponInHand(shooter)

        if not readyNow then
            clearSyntheticReadiness shooter.Value
            false
        else
            match engagementReadySince.TryGetValue(shooter.Value) with
            | true, struct (targetHandle, readySince)
                when targetHandle = target.Value ->
                now - readySince >= engagementSettleTime
            | _ ->
                engagementReadySince[shooter.Value] <-
                    struct (target.Value, now)
                nextLongRangeShotAt.Remove(shooter.Value) |> ignore
                false

    let tryGetWeaponProfile (shooter: Ped) =
        let weaponHash = weapons.GetSelectedWeapon(shooter)

        if weaponHash = 0u then
            None
        else
            match weaponProfiles.TryGetValue(shooter.Value) with
            | true, struct (cachedWeapon, maximumRange, intervalTicks, damage)
                when cachedWeapon = weaponHash ->
                Some struct (weaponHash, maximumRange, intervalTicks, damage)
            | _ ->
                let mutable maximumRange = 0.0f
                let mutable timeBetweenShots = 0.0f
                let mutable weaponDamage = 0.0f

                if weapons.TryGetCurrentMaximumRange(
                       shooter,
                       &maximumRange) &&
                   weapons.TryGetTimeBetweenShots(
                       weaponHash,
                       &timeBetweenShots) &&
                   weapons.TryGetDamage(
                       weaponHash,
                       &weaponDamage,
                       0u) then
                    let intervalTicks =
                        Math.Max(
                            1L,
                            int64 (
                                Math.Ceiling(
                                    float timeBetweenShots *
                                    float Stopwatch.Frequency)))

                    let damage =
                        Math.Max(
                            1,
                            int (MathF.Round(weaponDamage)))

                    weaponProfiles[shooter.Value] <-
                        struct (
                            weaponHash,
                            maximumRange,
                            intervalTicks,
                            damage)
                    nextLongRangeShotAt.Remove(shooter.Value) |> ignore

                    Some struct (
                        weaponHash,
                        maximumRange,
                        intervalTicks,
                        damage)
                else
                    weaponProfiles.Remove(shooter.Value) |> ignore
                    None

    let trySyntheticLongRangeShot
        now
        (shooter: Ped)
        (target: Ped)
        (head: Vector3) =

        let shooterPosition = entities.GetPosition(shooter)

        if not (isFiniteVector shooterPosition) ||
           not (isFiniteVector head) then
            false
        else
            let distance = Vector3.Distance(shooterPosition, head)

            if not (Single.IsFinite(distance)) ||
               distance < longRangeThreshold then
                false
            else
                match tryGetWeaponProfile shooter with
                | None ->
                    false
                | Some struct (
                    weaponHash,
                    maximumRange,
                    intervalTicks,
                    damage) ->
                    if distance > maximumRange ||
                       not (isSyntheticEngagementReady now shooter target) ||
                       peds.IsShooting(shooter) then
                        false
                    else
                        let mutable ammo = 0

                        if not (
                            weapons.TryGetAmmoInClip(
                                shooter,
                                weaponHash,
                                &ammo)) ||
                           ammo <= 0 then
                            false
                        else
                            let due =
                                match nextLongRangeShotAt.TryGetValue(shooter.Value) with
                                | true, nextAt -> now >= nextAt
                                | _ -> true

                            if not due then
                                false
                            elif ballistics.TryShootSyntheticBulletThroughPosition(
                                     shooter,
                                     head,
                                     weaponHash,
                                     damage) then
                                nextLongRangeShotAt[shooter.Value] <-
                                    now + intervalTicks

                                true
                            else
                                false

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
            renewLease shooter.Value (Stopwatch.GetTimestamp())

            Some relation

    member _.Observe(event: GunAimedAtEvent) =
        match
            observeRelation
                event.Sequence
                event.PerformanceCounter
                event.ShooterAddress
                (Ped(event.ShooterHandle))
                (Ped(event.VictimHandle))
                event.VictimAddress
        with
        | Some relation ->
            markThreat
                (Stopwatch.GetTimestamp())
                relation.Shooter
                relation.Target
            Some relation
        | None ->
            None

    member _.ObserveShotTarget(event: GunShotEvent, target: Ped) =
        match
            observeRelation
                event.Sequence
                event.PerformanceCounter
                event.ShooterAddress
                (Ped(event.ShooterHandle))
                target
                0UL
        with
        | Some relation ->
            markThreat
                (Stopwatch.GetTimestamp())
                relation.Shooter
                relation.Target
            Some relation
        | None ->
            None

    member _.ObserveThreat(event: EntityDamageEvent) =
        if event.VictimHandle = 0 ||
           event.CulpritHandle = 0 ||
           event.VictimAddress = 0UL ||
           event.CulpritAddress = 0UL ||
           event.VictimHandle = event.CulpritHandle then
            None
        else
            match
                observeRelation
                    event.Sequence
                    event.PerformanceCounter
                    event.VictimAddress
                    (Ped(event.VictimHandle))
                    (Ped(event.CulpritHandle))
                    event.CulpritAddress
            with
            | Some relation ->
                let now = Stopwatch.GetTimestamp()
                leaseUntil[relation.Shooter.Value] <-
                    now + threatAcquireLease
                markThreat now relation.Shooter relation.Target
                clearSyntheticReadiness relation.Shooter.Value
                Some relation
            | None ->
                None

    member _.ObserveNearMiss(event: GunShotWhizzedByEvent) =
        if event.ShooterHandle = 0 ||
           event.VictimHandle = 0 ||
           event.ShooterAddress = 0UL ||
           event.VictimAddress = 0UL ||
           event.ShooterHandle = event.VictimHandle then
            None
        else
            match
                observeRelation
                    event.Sequence
                    event.PerformanceCounter
                    event.VictimAddress
                    (Ped(event.VictimHandle))
                    (Ped(event.ShooterHandle))
                    event.ShooterAddress
            with
            | Some relation ->
                let now = Stopwatch.GetTimestamp()
                leaseUntil[relation.Shooter.Value] <-
                    now + threatAcquireLease
                markThreat now relation.Shooter relation.Target
                clearSyntheticReadiness relation.Shooter.Value
                Some relation
            | None ->
                None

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
                renewLease event.CulpritHandle (Stopwatch.GetTimestamp())
                Some updated
            | _ ->
                None

    member _.Advance() =
        let snapshot = relations.Values |> Seq.toArray
        let stale = ResizeArray<int>()
        let now = Stopwatch.GetTimestamp()

        for snapshotRelation in snapshot do
            match relations.TryGetValue(snapshotRelation.Shooter.Value) with
            | false, _ ->
                ()
            | true, currentRelation
                when currentRelation.SourceSequence <> snapshotRelation.SourceSequence ||
                     currentRelation.Target.Value <> snapshotRelation.Target.Value ->
                ()
            | true, relation ->
                let shooterAlive = peds.IsLivingHuman(relation.Shooter)
                let recovering =
                    shooterAlive &&
                    (peds.IsRagdoll(relation.Shooter) ||
                     peds.IsGettingUp(relation.Shooter))

                if recovering then
                    clearSyntheticReadiness relation.Shooter.Value

                let mutable currentTarget = Ped(0)
                let hasCombatTarget =
                    shooterAlive &&
                    combat.TryGetTarget(relation.Shooter, &currentTarget)

                let mutable effectiveRelation = relation

                if hasCombatTarget &&
                   currentTarget.Value <> 0 &&
                   currentTarget.Value <> relation.Shooter.Value &&
                   peds.IsLivingHuman(currentTarget) then
                    if currentTarget.Value <> relation.Target.Value then
                        let refreshed =
                            { relation with
                                Target = currentTarget
                                TargetAddress = 0UL
                                SourcePerformanceCounter = now }

                        relations[relation.Shooter.Value] <- refreshed
                        clearSyntheticReadiness relation.Shooter.Value
                        effectiveRelation <- refreshed

                    renewLease relation.Shooter.Value now

                let targetAlive =
                    peds.IsLivingHuman(effectiveRelation.Target)
                let addressesValid =
                    effectiveRelation.ShooterAddress <> 0UL
                let targetMatches =
                    hasCombatTarget &&
                    currentTarget.Value = effectiveRelation.Target.Value

                let valid =
                    addressesValid &&
                    shooterAlive &&
                    targetAlive &&
                    hasLease effectiveRelation.Shooter.Value now

                if valid && not recovering then
                    let mutable head = Vector3.Zero

                    if ballistics.TryGetPedBonePosition(
                           effectiveRelation.Target,
                           BoneTag.value effectiveRelation.TargetBone,
                           &head) then
                        if targetMatches then
                            let chest =
                                peds.GetChestPosition(effectiveRelation.Target)
                            let mutable retarget =
                                Unchecked.defaultof<GunTaskRetargetMeasurement>

                            ballistics.TryRetargetActiveGunTask(
                                effectiveRelation.Shooter,
                                effectiveRelation.Target,
                                chest,
                                head,
                                &retarget)
                            |> ignore

                        trySyntheticLongRangeShot
                            now
                            effectiveRelation.Shooter
                            effectiveRelation.Target
                            head
                        |> ignore
                elif not valid then
                    stale.Add(effectiveRelation.Shooter.Value)

        for shooterHandle in stale do
            removeRelation shooterHandle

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
        leaseUntil.Clear()
        weaponProfiles.Clear()
        nextLongRangeShotAt.Clear()
        engagementReadySince.Clear()
        threatTargets.Clear()