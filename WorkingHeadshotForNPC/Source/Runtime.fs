namespace PedHeadAim.Source

open System
open System.Collections.Generic
open System.Diagnostics
open System.Numerics
open LowLevelEvents.Source
open StandardGameOperations.Source

[<RequireQualifiedAccess>]
module private ResearchTaskType =
    [<Literal>]
    let GetUp = 16

    [<Literal>]
    let FallAndGetUp = 19

    [<Literal>]
    let VehicleMountedWeapon = 199

    [<Literal>]
    let VehicleGun = 200

    [<Literal>]
    let Gun = 290

    [<Literal>]
    let AimFromGround = 291

    [<Literal>]
    let AimGunVehicleDriveBy = 295

    [<Literal>]
    let Combat = 343

    [<Literal>]
    let ThreatResponse = 352

    [<Literal>]
    let ShootAtTarget = 356

    [<Literal>]
    let MoveWithinAttackWindow = 367

[<Sealed>]
type private AimWindowCandidate(relation: AimRelation, now: int64) =
    member val Relation = relation with get, set
    member val Stage = AimWindowStage.WaitingForAttackWindow with get, set
    member val LastTouched = now with get, set
    member val LastProbe : AimWindowProbe option = None with get, set
    member val HeadTargetApplied = false with get, set
    member val LastRefreshSucceeded = false with get, set
    member val TargetAvailable = true with get, set
    member val TargetGeneration = 1 with get, set

[<Struct>]
type private WindowShotProof =
    { ShotSequence: uint64
      ShooterAddress: uint64
      Target: Ped
      TargetAddress: uint64
      WeaponHash: uint32
      ProbeHeadAnchors: bool }

[<Sealed>]
type internal PedHeadAimRuntime(
    peds: IPedOperations,
    combat: ICombatOperations,
    ballistics: IBallisticOperations,
    weapons: IWeaponOperations,
    damage: IDamageOperations,
    configuration: HeadshotConfiguration,
    diagnostics: LongRangeDiagnostics) =

    let aims = AimRelationStore(peds, ballistics)
    let shots = ShotLedger()
    let candidates = Dictionary<int, AimWindowCandidate>()
    let removals = ResizeArray<int>()
    let pendingWindowShots = Dictionary<int, ResizeArray<WindowShotProof>>()
    let candidateLifetimeTicks = Stopwatch.Frequency * 15L
    let targetEvidenceLifetimeTicks = Stopwatch.Frequency / 4L

    let probe (shooter: Ped) =
        { GetUpTaskActive = peds.IsTaskActive(shooter, ResearchTaskType.GetUp)
          FallAndGetUpTaskActive = peds.IsTaskActive(shooter, ResearchTaskType.FallAndGetUp)
          GunTaskActive = peds.IsTaskActive(shooter, ResearchTaskType.Gun)
          VehicleGunTaskActive = peds.IsTaskActive(shooter, ResearchTaskType.VehicleGun)
          VehicleMountedWeaponTaskActive = peds.IsTaskActive(shooter, ResearchTaskType.VehicleMountedWeapon)
          AimFromGroundActive = peds.IsTaskActive(shooter, ResearchTaskType.AimFromGround)
          AimGunVehicleDriveByActive = peds.IsTaskActive(shooter, ResearchTaskType.AimGunVehicleDriveBy)
          ShootAtTargetActive = peds.IsTaskActive(shooter, ResearchTaskType.ShootAtTarget)
          MoveWithinAttackWindowActive = peds.IsTaskActive(shooter, ResearchTaskType.MoveWithinAttackWindow)
          CombatActive = peds.IsTaskActive(shooter, ResearchTaskType.Combat)
          ThreatResponseActive = peds.IsTaskActive(shooter, ResearchTaskType.ThreatResponse)
          WeaponInHand = weapons.IsWeaponInHand(shooter)
          ReadyToShoot = weapons.IsReadyToShoot(shooter)
          Ragdoll = peds.IsRagdoll(shooter)
          GettingUp = peds.IsGettingUp(shooter) }

    let hasActiveAimOrFirePath (currentProbe: AimWindowProbe) =
        currentProbe.GunTaskActive ||
        currentProbe.VehicleGunTaskActive ||
        currentProbe.VehicleMountedWeaponTaskActive ||
        currentProbe.AimFromGroundActive ||
        currentProbe.AimGunVehicleDriveByActive ||
        currentProbe.ShootAtTargetActive ||
        currentProbe.MoveWithinAttackWindowActive

    let stageName stage =
        match stage with
        | AimWindowStage.WaitingForAttackWindow -> "WAITING"
        | AimWindowStage.Positioning -> "POSITIONING"
        | AimWindowStage.HeadTrackWindow -> "HEAD_TRACK_WINDOW"

    let resetHeadLatch (candidate: AimWindowCandidate) =
        candidate.HeadTargetApplied <- false
        candidate.LastRefreshSucceeded <- false

    let tryGetBonePosition (target: Ped) (bone: BoneTag) =
        let mutable position = Vector3.Zero
        if ballistics.TryGetPedBonePosition(target, BoneTag.value bone, &position) then
            Some position
        else
            None

    let tryClosestPointOnForwardRay
        (startPoint: Vector3)
        (directionPoint: Vector3)
        (point: Vector3) =

        let path = directionPoint - startPoint
        let lengthSquared = path.LengthSquared()

        if not (Single.IsFinite(lengthSquared)) ||
           lengthSquared <= 0.000001f then
            None
        else
            let rawScale =
                Vector3.Dot(point - startPoint, path) / lengthSquared

            if not (Single.IsFinite(rawScale)) then
                None
            else
                let scale = MathF.Max(rawScale, 0.0f)
                let closestPoint = startPoint + path * scale

                if Single.IsFinite(closestPoint.X) &&
                   Single.IsFinite(closestPoint.Y) &&
                   Single.IsFinite(closestPoint.Z) then
                    Some(scale, closestPoint)
                else
                    None

    let tryGetHeadFrame (target: Ped) =
        let mutable frame = Unchecked.defaultof<PedBoneFrameMeasurement>
        if ballistics.TryGetPedBoneFrame(
            target,
            BoneTag.value BoneTag.Head,
            &frame) then
            Some frame
        else
            None

    let tryGetPedLocalPosition (target: Ped) (worldPosition: Vector3) =
        let mutable localPosition = Vector3.Zero
        if ballistics.TryGetPedLocalPosition(
            target,
            worldPosition,
            &localPosition) then
            Some localPosition
        else
            None

    let tryGetVehicleLocalPosition (target: Vehicle) (worldPosition: Vector3) =
        let mutable localPosition = Vector3.Zero
        if target.Value <> 0 &&
           ballistics.TryGetVehicleLocalPosition(
               target,
               worldPosition,
               &localPosition) then
            Some localPosition
        else
            None

    let captureHeadAnchors (target: Ped) =
        { SkelHead = tryGetBonePosition target BoneTag.Head
          IkHead = tryGetBonePosition target BoneTag.IkHead
          FacialRoot = tryGetBonePosition target BoneTag.FacialRoot
          LeftEye = tryGetBonePosition target BoneTag.LeftEye
          RightEye = tryGetBonePosition target BoneTag.RightEye
          LeftCheek = tryGetBonePosition target BoneTag.LeftCheek
          RightCheek = tryGetBonePosition target BoneTag.RightCheek
          BrowCenter = tryGetBonePosition target BoneTag.BrowCenter
          Jaw = tryGetBonePosition target BoneTag.Jaw }

    let removeCandidate shooterHandle =
        candidates.Remove(shooterHandle) |> ignore


    let rememberWindowShot shooterHandle (proof: WindowShotProof) =
        let bucket =
            match pendingWindowShots.TryGetValue(shooterHandle) with
            | true, existing -> existing
            | _ ->
                let created = ResizeArray<WindowShotProof>()
                pendingWindowShots.Add(shooterHandle, created)
                created

        bucket.Add(proof)
        while bucket.Count > 16 do
            bucket.RemoveAt(0)

    let tryTakeWindowShot (event: BulletImpactEvent) =
        match pendingWindowShots.TryGetValue(event.ShooterHandle) with
        | false, _ -> None
        | true, bucket ->
            let mutable index = bucket.Count - 1
            let mutable matched : WindowShotProof option = None

            while index >= 0 && Option.isNone matched do
                let proof = bucket[index]
                if proof.ShooterAddress = event.ShooterAddress &&
                   proof.ShotSequence < event.Sequence &&
                   (proof.WeaponHash = 0u ||
                    event.WeaponHash = 0u ||
                    proof.WeaponHash = event.WeaponHash) then
                    matched <- Some proof
                    bucket.RemoveAt(index)
                else
                    index <- index - 1

            if bucket.Count = 0 then
                pendingWindowShots.Remove(event.ShooterHandle) |> ignore

            matched

    let recordProbeIfChanged (candidate: AimWindowCandidate) (currentProbe: AimWindowProbe) =
        if candidate.LastProbe <> Some currentProbe then
            candidate.LastProbe <- Some currentProbe
            diagnostics.RecordAimWindowProbe(
                stageName candidate.Stage,
                "ProbeChanged",
                candidate.Relation,
                currentProbe)

    let openHeadTrackWindow (candidate: AimWindowCandidate) (currentProbe: AimWindowProbe) reason =
        candidate.Stage <- AimWindowStage.HeadTrackWindow
        resetHeadLatch candidate
        diagnostics.RecordAimWindowProbe(
            "WINDOW_OPEN",
            reason,
            candidate.Relation,
            currentProbe)

    let closeHeadTrackWindow (candidate: AimWindowCandidate) (currentProbe: AimWindowProbe) reason nextStage =
        if candidate.Stage = AimWindowStage.HeadTrackWindow then
            diagnostics.RecordAimWindowProbe(
                "WINDOW_CANCELLED",
                reason,
                candidate.Relation,
                currentProbe)
        candidate.Stage <- nextStage
        resetHeadLatch candidate

    let applyHeadTarget (candidate: AimWindowCandidate) (reason: string) =
        let relation = candidate.Relation
        let mutable head = Vector3.Zero
        let hasHead =
            ballistics.TryGetPedBonePosition(
                relation.Target,
                BoneTag.value relation.TargetBone,
                &head)

        let chest = peds.GetChestPosition(relation.Target)

        let fail failureReason =
            if candidate.LastRefreshSucceeded || not candidate.HeadTargetApplied then
                diagnostics.RecordHeadTarget(
                    "TARGET_FAILED",
                    failureReason,
                    relation,
                    chest,
                    head)

            candidate.LastRefreshSucceeded <- false
            false

        if not hasHead then
            fail "HeadBoneUnavailable"
        else
            let target =
                chest + (head - chest) * configuration.HeadTargetRatio

            match aims.TryRetargetHead(relation, chest, target) with
            | Some measurement ->
                diagnostics.RecordHeadTargetMeasurement(
                    "TARGET_APPLIED",
                    reason,
                    relation,
                    measurement.Strategy.ToString(),
                    measurement.TargetVehicle.Value,
                    chest,
                    head,
                    measurement.ReferenceOffset,
                    measurement.DesiredOffset,
                    measurement.TargetOffset,
                    measurement.TargetWorldPosition)

                candidate.HeadTargetApplied <- true
                candidate.LastRefreshSucceeded <- true
                true
            | Option.None ->
                fail "GunTaskRetargetFailed"

    let updateCandidateRelation
        (reason: string)
        (candidate: AimWindowCandidate)
        (relation: AimRelation) =

        let oldTarget = candidate.Relation.Target.Value
        let targetChanged = oldTarget <> relation.Target.Value
        candidate.Relation <- relation
        candidate.LastTouched <- Stopwatch.GetTimestamp()

        if targetChanged then
            candidate.TargetGeneration <- candidate.TargetGeneration + 1
            candidate.TargetAvailable <- true
            resetHeadLatch candidate
            diagnostics.RecordTargetRelation(
                "TRANSITION",
                reason,
                relation.Shooter.Value,
                relation.ShooterAddress,
                oldTarget,
                relation.Target.Value,
                candidate.TargetGeneration,
                stageName candidate.Stage)

            if candidate.Stage = AimWindowStage.HeadTrackWindow then
                applyHeadTarget candidate "TargetTransition" |> ignore
        elif not candidate.TargetAvailable then
            candidate.TargetAvailable <- true
            resetHeadLatch candidate
            diagnostics.RecordTargetRelation(
                "ACQUIRED",
                reason,
                relation.Shooter.Value,
                relation.ShooterAddress,
                0,
                relation.Target.Value,
                candidate.TargetGeneration,
                stageName candidate.Stage)

            if candidate.Stage = AimWindowStage.HeadTrackWindow then
                applyHeadTarget candidate "TargetAcquired" |> ignore

    let markTargetUnavailable reason (candidate: AimWindowCandidate) =
        if candidate.TargetAvailable then
            candidate.TargetAvailable <- false
            diagnostics.RecordTargetRelation(
                "GAP",
                reason,
                candidate.Relation.Shooter.Value,
                candidate.Relation.ShooterAddress,
                candidate.Relation.Target.Value,
                0,
                candidate.TargetGeneration,
                stageName candidate.Stage)

    let resolveGameTargetRelation (relation: AimRelation) =
        let mutable combatTarget = Ped(0)
        let hasCombatTarget =
            combat.TryGetTarget(relation.Shooter, &combatTarget) &&
            combatTarget.Value <> 0 &&
            combatTarget.Value <> relation.Shooter.Value &&
            peds.IsLivingHuman(combatTarget)

        if hasCombatTarget && combatTarget.Value <> relation.Target.Value then
            { relation with
                Target = combatTarget
                TargetAddress = 0UL
                TargetBone = BoneTag.Head
                SourcePerformanceCounter = Stopwatch.GetTimestamp() }
        else
            relation

    let trackRelation reason (relation: AimRelation) =
        let resolved = resolveGameTargetRelation relation
        let now = Stopwatch.GetTimestamp()

        match candidates.TryGetValue(resolved.Shooter.Value) with
        | true, candidate
            when candidate.Relation.ShooterAddress = resolved.ShooterAddress ->
            updateCandidateRelation reason candidate resolved
        | _ ->
            let candidate = AimWindowCandidate(resolved, now)
            candidates[resolved.Shooter.Value] <- candidate
            let currentProbe = probe resolved.Shooter
            candidate.LastProbe <- Some currentProbe
            diagnostics.RecordTargetRelation(
                "ACQUIRED",
                reason,
                resolved.Shooter.Value,
                resolved.ShooterAddress,
                0,
                resolved.Target.Value,
                candidate.TargetGeneration,
                stageName candidate.Stage)
            diagnostics.RecordAimWindowProbe(
                "CANDIDATE",
                reason,
                resolved,
                currentProbe)

    member _.ObserveAim(event: GunAimedAtEvent) =
        diagnostics.RecordEvent(
            "GunAimedAt",
            event.Sequence,
            event.ShooterHandle,
            event.ShooterAddress,
            event.VictimHandle,
            event.VictimAddress,
            0u)

        match aims.Observe(event) with
        | Some relation ->
            trackRelation "GunAimedAt" relation
            Some relation
        | None ->
            None

    member _.ObserveNearMiss(event: GunShotWhizzedByEvent) =
        diagnostics.RecordEvent(
            "GunShotWhizzedBy",
            event.Sequence,
            event.ShooterHandle,
            event.ShooterAddress,
            event.VictimHandle,
            event.VictimAddress,
            0u)

        match aims.ObserveNearMiss(event) with
        | Some relation -> trackRelation "GunShotWhizzedBy" relation
        | None -> ()

    member _.ObserveShot(event: GunShotEvent) =
        diagnostics.RecordEvent(
            "GunShot",
            event.Sequence,
            event.ShooterHandle,
            event.ShooterAddress,
            0,
            0UL,
            event.WeaponHash)

        let shooter = Ped(event.ShooterHandle)
        let player = peds.GetPlayerPed()
        let npcShooter =
            shooter.Value <> 0 &&
            (player.Value = 0 || shooter.Value <> player.Value)

        if npcShooter then
            match candidates.TryGetValue(shooter.Value) with
            | true, candidate ->
                let shotProbe = probe shooter

                diagnostics.RecordAimWindowProbe(
                    "SHOT_PROBE",
                    "GunShot",
                    candidate.Relation,
                    shotProbe)

                if candidate.Stage = AimWindowStage.HeadTrackWindow &&
                   candidate.HeadTargetApplied then
                    diagnostics.RecordWindowShot(
                        (if candidate.TargetAvailable then
                             "SHOT_IN_WINDOW"
                         else
                             "SHOT_HELD_CORRECTION"),
                        candidate.Relation,
                        event.Sequence,
                        event.WeaponHash)

                    rememberWindowShot
                        shooter.Value
                        { ShotSequence = event.Sequence
                          ShooterAddress = event.ShooterAddress
                          Target = candidate.Relation.Target
                          TargetAddress = candidate.Relation.TargetAddress
                          WeaponHash = event.WeaponHash
                          ProbeHeadAnchors = false }

                elif candidate.Stage = AimWindowStage.HeadTrackWindow &&
                     shotProbe.VehicleMountedWeaponTaskActive then
                    diagnostics.RecordWindowShot(
                        "SHOT_OBSERVED_UNMODIFIED",
                        candidate.Relation,
                        event.Sequence,
                        event.WeaponHash)

                    rememberWindowShot
                        shooter.Value
                        { ShotSequence = event.Sequence
                          ShooterAddress = event.ShooterAddress
                          Target = candidate.Relation.Target
                          TargetAddress = candidate.Relation.TargetAddress
                          WeaponHash = event.WeaponHash
                          ProbeHeadAnchors = true }

                elif candidate.Stage = AimWindowStage.HeadTrackWindow &&
                     not candidate.TargetAvailable then
                    diagnostics.RecordWindowShot(
                        "SHOT_TARGET_UNAVAILABLE",
                        candidate.Relation,
                        event.Sequence,
                        event.WeaponHash)
                else
                    diagnostics.RecordWindowShot(
                        "SHOT_OUTSIDE_WINDOW",
                        candidate.Relation,
                        event.Sequence,
                        event.WeaponHash)

                candidate.LastTouched <- Stopwatch.GetTimestamp()
            | _ -> ()

            let relation =
                match candidates.TryGetValue(shooter.Value) with
                | true, candidate
                    when (candidate.TargetAvailable || candidate.HeadTargetApplied) &&
                         candidate.Relation.ShooterAddress = event.ShooterAddress &&
                         peds.IsLivingHuman(candidate.Relation.Target) ->
                    Some candidate.Relation
                | _ ->
                    aims.TryGet(shooter)

            let fallbackTarget =
                relation |> Option.map (fun value -> value.Target)

            shots.Observe(event, relation, fallbackTarget)

    member _.ObserveImpact(event: BulletImpactEvent) =
        let matched = shots.ObserveImpact(event)
        diagnostics.RecordImpact(event, matched)

        match tryTakeWindowShot event with
        | Some proof when peds.IsLivingHuman(proof.Target) ->
            let anchors = captureHeadAnchors proof.Target

            match anchors.SkelHead with
            | Some head ->
                let chest = peds.GetChestPosition(proof.Target)
                diagnostics.RecordWindowImpact(
                    proof.ShotSequence,
                    event.Sequence,
                    event.ShooterHandle,
                    proof.Target.Value,
                    event.SourcePosition,
                    event.ImpactPosition,
                    head,
                    chest)
            | None -> ()

            if proof.ProbeHeadAnchors then
                let targetVehicle = peds.GetCurrentVehicle(proof.Target)
                diagnostics.RecordHeadAnchorProbe(
                    proof.ShotSequence,
                    event.Sequence,
                    event.ShooterHandle,
                    proof.Target.Value,
                    targetVehicle.Value,
                    event.SourcePosition,
                    event.ImpactPosition,
                    anchors)

                match anchors.SkelHead with
                | Some headWorld ->
                    match tryClosestPointOnForwardRay
                        event.SourcePosition
                        event.ImpactPosition
                        headWorld with
                    | Some(_, rayClosest) ->
                        let headFrame = tryGetHeadFrame proof.Target
                        let headPedLocal =
                            tryGetPedLocalPosition proof.Target headWorld
                        let rayPedLocal =
                            tryGetPedLocalPosition proof.Target rayClosest
                        let headVehicleLocal =
                            tryGetVehicleLocalPosition targetVehicle headWorld
                        let rayVehicleLocal =
                            tryGetVehicleLocalPosition targetVehicle rayClosest

                        diagnostics.RecordAimReferenceProbe(
                            proof.ShotSequence,
                            event.Sequence,
                            event.ShooterHandle,
                            proof.Target.Value,
                            targetVehicle.Value,
                            event.SourcePosition,
                            event.ImpactPosition,
                            headWorld,
                            headFrame,
                            headPedLocal,
                            rayPedLocal,
                            headVehicleLocal,
                            rayVehicleLocal)
                    | None -> ()
                | None -> ()
        | _ -> ()

    member _.ObserveMelee(event: MeleeActionEvent) =
        shots.ObserveMelee(event)
        diagnostics.RecordMelee(event)

    member _.ObserveDamage(event: EntityDamageEvent) =
        diagnostics.RecordDamage(
            event.Sequence,
            event.CulpritHandle,
            event.CulpritAddress,
            event.VictimHandle,
            event.VictimAddress,
            event.WeaponHash,
            event.BaseDamage)

        let victim = Ped(event.VictimHandle)
        let mutable boneTag = 0us
        let boneAvailable =
            event.VictimHandle <> 0 &&
            peds.TryConsumeLastDamageBone(victim, &boneTag)

        let isHead =
            boneAvailable &&
            boneTag = BoneTag.value BoneTag.Head

        diagnostics.RecordDamageBoneClassification(
            event.Sequence,
            event.VictimHandle,
            boneAvailable,
            boneTag,
            isHead)

        if event.VictimHandle <> 0 &&
           event.CulpritHandle <> 0 &&
           event.VictimAddress <> 0UL &&
           event.CulpritAddress <> 0UL then
            match aims.ConfirmDamageTarget(event) with
            | Some relation -> trackRelation "DamageConfirm" relation
            | None -> ()

            match aims.ObserveThreat(event) with
            | Some relation -> trackRelation "DamageThreat" relation
            | None -> ()

            let culprit = Ped(event.CulpritHandle)
            let player = peds.GetPlayerPed()

            let npcShooter =
                culprit.Value <> victim.Value &&
                peds.IsLivingHuman(culprit) &&
                (player.Value = 0 || culprit.Value <> player.Value)

            if npcShooter && peds.IsHuman(victim) && isHead then
                let weaponHash = event.WeaponHash

                if weaponHash = 0u ||
                   weapons.GetDamageType(weaponHash) <> HeadshotDamage.BulletDamageType then
                    diagnostics.RecordHeadshotDecision(
                        "REJECTED",
                        "NotBulletDamage",
                        event.Sequence,
                        0UL,
                        0UL,
                        event.CulpritHandle,
                        event.VictimHandle,
                        weaponHash,
                        0.0f,
                        configuration.HeadshotMultiplier,
                        0,
                        "ConfigurationFallback",
                        "None")
                else
                    let claimedShot = shots.TryClaim(event)
                    let shotSequence, impactSequence =
                        match claimedShot with
                        | Some shot ->
                            shot.Sequence,
                            defaultArg shot.ImpactSequence 0UL
                        | None ->
                            0UL, 0UL

                    let mutable weaponDamage = 0.0f
                    let baseDamage =
                        if Single.IsFinite(event.BaseDamage) &&
                           event.BaseDamage > 0.0f then
                            Some(event.BaseDamage, "Event")
                        elif weapons.TryGetDamage(weaponHash, &weaponDamage, 0u) then
                            Some(weaponDamage, "Weapon")
                        else
                            None

                    match baseDamage with
                    | Some(resolvedBaseDamage, baseDamageSource) ->
                        match
                            HeadshotDamage.tryCalculateAdditionalDamage
                                configuration.HeadshotMultiplier
                                resolvedBaseDamage
                        with
                        | Some additionalDamage ->
                            damage.ApplyPedHealthDamage(victim, additionalDamage)
                            diagnostics.RecordHeadshotDecision(
                                "APPLIED",
                                "NpcBulletHead",
                                event.Sequence,
                                shotSequence,
                                impactSequence,
                                event.CulpritHandle,
                                event.VictimHandle,
                                weaponHash,
                                resolvedBaseDamage,
                                configuration.HeadshotMultiplier,
                                additionalDamage,
                                "ConfigurationFallback",
                                baseDamageSource)
                        | None ->
                            diagnostics.RecordHeadshotDecision(
                                "REJECTED",
                                "AdditionalDamageUnavailable",
                                event.Sequence,
                                shotSequence,
                                impactSequence,
                                event.CulpritHandle,
                                event.VictimHandle,
                                weaponHash,
                                resolvedBaseDamage,
                                configuration.HeadshotMultiplier,
                                0,
                                "ConfigurationFallback",
                                baseDamageSource)
                    | None ->
                        diagnostics.RecordHeadshotDecision(
                            "REJECTED",
                            "BaseDamageUnavailable",
                            event.Sequence,
                            shotSequence,
                            impactSequence,
                            event.CulpritHandle,
                            event.VictimHandle,
                            weaponHash,
                            0.0f,
                            configuration.HeadshotMultiplier,
                            0,
                            "ConfigurationFallback",
                            "None")

    member _.AdvanceHeadTrackWindows() =
        if candidates.Count <> 0 then
            let now = Stopwatch.GetTimestamp()
            removals.Clear()

            for KeyValue(shooterHandle, candidate) in candidates do
                let shooter = candidate.Relation.Shooter

                if not (peds.IsLivingHuman(shooter)) then
                    removals.Add(shooterHandle)
                else
                    let currentProbe = probe shooter

                    if hasActiveAimOrFirePath currentProbe then
                        candidate.LastTouched <- now

                    if now - candidate.LastTouched > candidateLifetimeTicks then
                        diagnostics.RecordAimWindowProbe(
                            "EXPIRED",
                            "CandidateLifetime",
                            candidate.Relation,
                            currentProbe)
                        removals.Add(shooterHandle)
                    else
                        let halfRiseAimPath =
                            currentProbe.GunTaskActive &&
                            currentProbe.AimFromGroundActive

                        let mountedWeaponAimPath =
                            currentProbe.VehicleMountedWeaponTaskActive &&
                            currentProbe.CombatActive

                        let driveByAimPath =
                            currentProbe.VehicleGunTaskActive ||
                            (currentProbe.GunTaskActive &&
                             currentProbe.AimGunVehicleDriveByActive)

                        let standingAimPath =
                            currentProbe.GunTaskActive &&
                            currentProbe.ShootAtTargetActive

                        let mutable combatTarget = Ped(0)
                        let hasCombatTarget =
                            combat.TryGetTarget(shooter, &combatTarget) &&
                            combatTarget.Value <> 0 &&
                            combatTarget.Value <> shooter.Value &&
                            peds.IsLivingHuman(combatTarget)

                        if hasCombatTarget then
                            let storedRelation = aims.TryGet(shooter)
                            let relation =
                                match storedRelation with
                                | Some value when value.Target.Value = combatTarget.Value ->
                                    value
                                | _ ->
                                    { candidate.Relation with
                                        Target = combatTarget
                                        TargetAddress = 0UL
                                        TargetBone = BoneTag.Head
                                        SourcePerformanceCounter = now }

                            updateCandidateRelation "CombatTarget" candidate relation
                        else
                            match aims.TryGet(shooter) with
                            | Some relation
                                when now >= relation.SourcePerformanceCounter &&
                                     now - relation.SourcePerformanceCounter <= targetEvidenceLifetimeTicks ->
                                updateCandidateRelation "RecentTargetEvent" candidate relation
                            | _ ->
                                markTargetUnavailable "GameTargetUnavailable" candidate

                        recordProbeIfChanged candidate currentProbe

                        let gunControllerActive =
                            currentProbe.GunTaskActive ||
                            currentProbe.VehicleGunTaskActive

                        if mountedWeaponAimPath then
                            if candidate.Stage <> AimWindowStage.HeadTrackWindow then
                                openHeadTrackWindow
                                    candidate
                                    currentProbe
                                    "VehicleMountedWeaponObserveOnly"

                            resetHeadLatch candidate
                        elif gunControllerActive then
                            if candidate.Stage <> AimWindowStage.HeadTrackWindow then
                                openHeadTrackWindow
                                    candidate
                                    currentProbe
                                    (if driveByAimPath then
                                         "VehicleDriveBy"
                                     elif halfRiseAimPath then
                                         "AimFromGround"
                                     elif standingAimPath then
                                         "ShootAtTarget"
                                     else
                                         "GunControllerActive")

                            if candidate.TargetAvailable then
                                applyHeadTarget candidate "PoseRefresh" |> ignore
                        elif currentProbe.MoveWithinAttackWindowActive then
                            if candidate.Stage <> AimWindowStage.Positioning then
                                closeHeadTrackWindow
                                    candidate
                                    currentProbe
                                    "MoveWithinAttackWindowWithoutGunController"
                                    AimWindowStage.Positioning
                                diagnostics.RecordAimWindowProbe(
                                    "POSITIONING",
                                    "MoveWithinAttackWindowWithoutGunController",
                                    candidate.Relation,
                                    currentProbe)
                        else
                            if candidate.Stage = AimWindowStage.HeadTrackWindow then
                                closeHeadTrackWindow
                                    candidate
                                    currentProbe
                                    (if not currentProbe.GunTaskActive &&
                                        not currentProbe.VehicleGunTaskActive &&
                                        not currentProbe.VehicleMountedWeaponTaskActive then
                                         "WeaponAimTaskEnded"
                                     else
                                         "AimPathEnded")
                                    AimWindowStage.WaitingForAttackWindow
                            elif candidate.Stage = AimWindowStage.Positioning then
                                candidate.Stage <- AimWindowStage.WaitingForAttackWindow
                                diagnostics.RecordAimWindowProbe(
                                    "WAITING",
                                    "PositioningEndedWithoutAimPath",
                                    candidate.Relation,
                                    currentProbe)

            for shooterHandle in removals do
                removeCandidate shooterHandle

    member _.Clear() =
        candidates.Clear()
        removals.Clear()
        pendingWindowShots.Clear()
        aims.Clear()
        shots.Clear()