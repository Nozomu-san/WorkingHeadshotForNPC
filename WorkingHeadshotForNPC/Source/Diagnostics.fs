namespace PedHeadAim.Source

open System
open System.Globalization
open System.IO
open System.Numerics
open LowLevelEvents.Source
open System.Text
open StandardGameOperations.Source

[<Sealed>]
type internal LongRangeDiagnostics(logPath: string) =
    let gate = obj()
    let mutable disposed = false
    let mutable writer : StreamWriter option = None

    let formatSingle (value: single) =
        if Single.IsFinite(value) then
            value.ToString("0.###", CultureInfo.InvariantCulture)
        else
            value.ToString(CultureInfo.InvariantCulture)

    let formatVector (value: Vector3) =
        $"({formatSingle value.X},{formatSingle value.Y},{formatSingle value.Z})"

    let isFiniteVector (value: Vector3) =
        Single.IsFinite(value.X) &&
        Single.IsFinite(value.Y) &&
        Single.IsFinite(value.Z)

    let tryPointToSegment (startPoint: Vector3) (endPoint: Vector3) (point: Vector3) =
        let path = endPoint - startPoint
        let lengthSquared = path.LengthSquared()

        if not (isFiniteVector startPoint) ||
           not (isFiniteVector endPoint) ||
           not (isFiniteVector point) ||
           not (Single.IsFinite(lengthSquared)) ||
           lengthSquared <= 0.000001f then
            None
        else
            let rawFraction =
                Vector3.Dot(point - startPoint, path) / lengthSquared

            if not (Single.IsFinite(rawFraction)) then
                None
            else
                let fraction = Math.Clamp(rawFraction, 0.0f, 1.0f)
                let closestPoint = startPoint + path * fraction
                let delta = closestPoint - point
                let distance = delta.Length()

                if isFiniteVector closestPoint &&
                   isFiniteVector delta &&
                   Single.IsFinite(distance) then
                    Some(fraction, closestPoint, delta, distance)
                else
                    None

    let tryPointToForwardRay (startPoint: Vector3) (directionPoint: Vector3) (point: Vector3) =
        let path = directionPoint - startPoint
        let lengthSquared = path.LengthSquared()

        if not (isFiniteVector startPoint) ||
           not (isFiniteVector directionPoint) ||
           not (isFiniteVector point) ||
           not (Single.IsFinite(lengthSquared)) ||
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
                let delta = closestPoint - point
                let distance = delta.Length()

                if isFiniteVector closestPoint &&
                   isFiniteVector delta &&
                   Single.IsFinite(distance) then
                    Some(scale, closestPoint, delta, distance)
                else
                    None

    let midpoint (left: Vector3 option) (right: Vector3 option) =
        match left, right with
        | Some first, Some second ->
            let value = (first + second) * 0.5f
            if isFiniteVector value then Some value else None
        | _ -> None

    let writeLine (payload: string) =
        lock gate (fun () ->
            if not disposed then
                match writer with
                | Some output ->
                    output.Write(DateTime.Now.ToString("O", CultureInfo.InvariantCulture))
                    output.Write(' ')
                    output.WriteLine(payload)
                | None -> ())

    do
        try
            let path = Path.GetFullPath(logPath)
            let stream =
                new FileStream(
                    path,
                    FileMode.Create,
                    FileAccess.Write,
                    FileShare.ReadWrite,
                    64 * 1024,
                    FileOptions.SequentialScan)
            let output =
                new StreamWriter(
                    stream,
                    UTF8Encoding(false),
                    64 * 1024)
            output.AutoFlush <- false
            writer <- Some output
            writeLine "LIFECYCLE state=START"
            writeLine "RESEARCH taskSource=GET_IS_TASK_ACTIVE scope=activeCandidates polling=bounded"
        with
        | :? IOException
        | :? UnauthorizedAccessException
        | :? ArgumentException
        | :? NotSupportedException ->
            writer <- None

    member _.RecordEvent(
        kind: string,
        sequence: uint64,
        shooterHandle: int,
        shooterAddress: uint64,
        targetHandle: int,
        targetAddress: uint64,
        weaponHash: uint32) =

        writeLine (
            $"EVENT kind={kind} seq={sequence} shooter={shooterHandle} " +
            $"shooterAddr=0x{shooterAddress:X} target={targetHandle} " +
            $"targetAddr=0x{targetAddress:X} weapon=0x{weaponHash:X8}")

    member _.RecordImpact(event: BulletImpactEvent, matched: bool) =
        writeLine (
            $"EVENT kind=BulletImpact seq={event.Sequence} shooter={event.ShooterHandle} " +
            $"shooterAddr=0x{event.ShooterAddress:X} weapon=0x{event.WeaponHash:X8} " +
            $"source={formatVector event.SourcePosition} impact={formatVector event.ImpactPosition} " +
            $"matchedShot={matched}")

    member _.RecordMelee(event: MeleeActionEvent) =
        writeLine (
            $"EVENT kind=MeleeAction seq={event.Sequence} entity={event.RelatedEntityHandle} " +
            $"entityAddr=0x{event.RelatedEntityAddress:X} stream={event.Stream}")

    member _.RecordDamage(
        sequence: uint64,
        culpritHandle: int,
        culpritAddress: uint64,
        victimHandle: int,
        victimAddress: uint64,
        weaponHash: uint32,
        baseDamage: single) =

        writeLine (
            $"EVENT kind=Damage seq={sequence} shooter={culpritHandle} " +
            $"shooterAddr=0x{culpritAddress:X} target={victimHandle} " +
            $"targetAddr=0x{victimAddress:X} weapon=0x{weaponHash:X8} " +
            $"baseDamage={formatSingle baseDamage}")

    member _.RecordDamageBoneClassification(
        sequence: uint64,
        victimHandle: int,
        boneAvailable: bool,
        boneTag: uint16,
        isHead: bool) =

        writeLine (
            $"DAMAGE_CLASSIFICATION seq={sequence} target={victimHandle} " +
            $"boneAvailable={boneAvailable} boneTag=0x{boneTag:X4} isHead={isHead}")

    member _.RecordHeadshotDecision(
        state: string,
        reason: string,
        damageSequence: uint64,
        shotSequence: uint64,
        impactSequence: uint64,
        shooterHandle: int,
        targetHandle: int,
        weaponHash: uint32,
        baseDamage: single,
        multiplier: int,
        additionalDamage: int,
        multiplierSource: string,
        baseDamageSource: string) =

        writeLine (
            $"HEADSHOT state={state} reason={reason} damageSeq={damageSequence} " +
            $"shotSeq={shotSequence} impactSeq={impactSequence} shooter={shooterHandle} " +
            $"target={targetHandle} weapon=0x{weaponHash:X8} " +
            $"baseDamage={formatSingle baseDamage} multiplier={multiplier} " +
            $"additionalDamage={additionalDamage} multiplierSource={multiplierSource} " +
            $"baseDamageSource={baseDamageSource}")

    member _.RecordAimWindowProbe(
        state: string,
        reason: string,
        relation: AimRelation,
        probe: AimWindowProbe) =

        writeLine (
            $"AIM_WINDOW state={state} reason={reason} shooter={relation.Shooter.Value} " +
            $"shooterAddr=0x{relation.ShooterAddress:X} target={relation.Target.Value} " +
            $"targetAddr=0x{relation.TargetAddress:X} sourceSeq={relation.SourceSequence} " +
            $"sourceQpc={relation.SourcePerformanceCounter} getUpTask={probe.GetUpTaskActive} " +
            $"fallAndGetUpTask={probe.FallAndGetUpTaskActive} " +
            $"gunTask={probe.GunTaskActive} vehicleGun={probe.VehicleGunTaskActive} " +
            $"vehicleMountedWeapon={probe.VehicleMountedWeaponTaskActive} " +
            $"aimFromGround={probe.AimFromGroundActive} " +
            $"aimGunVehicleDriveBy={probe.AimGunVehicleDriveByActive} " +
            $"shootAtTarget={probe.ShootAtTargetActive} " +
            $"moveWithinAttackWindow={probe.MoveWithinAttackWindowActive} " +
            $"combat={probe.CombatActive} threatResponse={probe.ThreatResponseActive} " +
            $"weaponInHand={probe.WeaponInHand} ready={probe.ReadyToShoot} " +
            $"ragdoll={probe.Ragdoll} gettingUp={probe.GettingUp}")

    member _.RecordTargetRelation(
        state: string,
        reason: string,
        shooterHandle: int,
        shooterAddress: uint64,
        oldTarget: int,
        newTarget: int,
        generation: int,
        stage: string) =

        writeLine (
            $"TARGET_RELATION state={state} reason={reason} shooter={shooterHandle} " +
            $"shooterAddr=0x{shooterAddress:X} oldTarget={oldTarget} newTarget={newTarget} " +
            $"generation={generation} stage={stage}")

    member _.RecordHeadTarget(
        state: string,
        reason: string,
        relation: AimRelation,
        chestWorld: Vector3,
        headWorld: Vector3) =

        let span = Vector3.Distance(chestWorld, headWorld)
        writeLine (
            $"HEAD_TARGET state={state} reason={reason} shooter={relation.Shooter.Value} " +
            $"target={relation.Target.Value} chest={formatVector chestWorld} " +
            $"head={formatVector headWorld} chestHeadSpan={formatSingle span}")

    member _.RecordHeadTargetMeasurement(
        state: string,
        reason: string,
        relation: AimRelation,
        strategy: string,
        targetVehicle: int,
        chestWorld: Vector3,
        headWorld: Vector3,
        referenceOffset: Vector3,
        desiredOffset: Vector3,
        targetOffset: Vector3,
        targetWorldPosition: Vector3) =

        let span = Vector3.Distance(chestWorld, headWorld)
        writeLine (
            $"HEAD_TARGET state={state} reason={reason} shooter={relation.Shooter.Value} " +
            $"target={relation.Target.Value} strategy={strategy} targetVehicle={targetVehicle} " +
            $"chest={formatVector chestWorld} head={formatVector headWorld} " +
            $"chestHeadSpan={formatSingle span} referenceOffset={formatVector referenceOffset} " +
            $"desiredOffset={formatVector desiredOffset} targetOffset={formatVector targetOffset} " +
            $"worldTarget={formatVector targetWorldPosition}")

    member _.RecordWindowShot(
        state: string,
        relation: AimRelation,
        sequence: uint64,
        weaponHash: uint32) =

        writeLine (
            $"WINDOW_SHOT state={state} seq={sequence} shooter={relation.Shooter.Value} " +
            $"shooterAddr=0x{relation.ShooterAddress:X} target={relation.Target.Value} " +
            $"targetAddr=0x{relation.TargetAddress:X} weapon=0x{weaponHash:X8}")

    member _.RecordWindowImpact(
        shotSequence: uint64,
        impactSequence: uint64,
        shooterHandle: int,
        targetHandle: int,
        source: Vector3,
        impact: Vector3,
        headWorld: Vector3,
        chestWorld: Vector3) =

        let headDistance = Vector3.Distance(impact, headWorld)
        let chestDistance = Vector3.Distance(impact, chestWorld)

        let headRay =
            match tryPointToSegment source impact headWorld with
            | Some(fraction, closestPoint, delta, distance) ->
                $" rayDistanceToHead={formatSingle distance} " +
                $"headRayFraction={formatSingle fraction} " +
                $"headRayClosest={formatVector closestPoint} " +
                $"headRayDelta={formatVector delta}"
            | None ->
                " rayDistanceToHead=unavailable"

        let chestRay =
            match tryPointToSegment source impact chestWorld with
            | Some(fraction, closestPoint, delta, distance) ->
                $" rayDistanceToChest={formatSingle distance} " +
                $"chestRayFraction={formatSingle fraction} " +
                $"chestRayClosest={formatVector closestPoint} " +
                $"chestRayDelta={formatVector delta}"
            | None ->
                " rayDistanceToChest=unavailable"

        writeLine (
            $"WINDOW_IMPACT shotSeq={shotSequence} impactSeq={impactSequence} " +
            $"shooter={shooterHandle} target={targetHandle} source={formatVector source} " +
            $"impact={formatVector impact} head={formatVector headWorld} " +
            $"chest={formatVector chestWorld} distanceToHead={formatSingle headDistance} " +
            $"distanceToChest={formatSingle chestDistance}" +
            headRay +
            chestRay)

    member _.RecordHeadAnchorProbe(
        shotSequence: uint64,
        impactSequence: uint64,
        shooterHandle: int,
        targetHandle: int,
        targetVehicle: int,
        source: Vector3,
        impact: Vector3,
        anchors: HeadAnchorSnapshot) =

        let eyeCenter = midpoint anchors.LeftEye anchors.RightEye
        let cheekCenter = midpoint anchors.LeftCheek anchors.RightCheek
        let faceInterior = midpoint eyeCenter cheekCenter
        let headInterior = midpoint anchors.SkelHead faceInterior

        let formatAnchor (name: string) (point: Vector3 option) =
            match point with
            | None ->
                $"{name}=unavailable"
            | Some value ->
                match tryPointToSegment source impact value with
                | Some(fraction, closestPoint, delta, distance) ->
                    $"{name}={formatVector value} " +
                    $"{name}RayDistance={formatSingle distance} " +
                    $"{name}RayFraction={formatSingle fraction} " +
                    $"{name}RayClosest={formatVector closestPoint} " +
                    $"{name}RayDelta={formatVector delta}"
                | None ->
                    $"{name}={formatVector value} {name}RayDistance=unavailable"

        let samples =
            [ formatAnchor "skelHead" anchors.SkelHead
              formatAnchor "ikHead" anchors.IkHead
              formatAnchor "facialRoot" anchors.FacialRoot
              formatAnchor "leftEye" anchors.LeftEye
              formatAnchor "rightEye" anchors.RightEye
              formatAnchor "eyeCenter" eyeCenter
              formatAnchor "leftCheek" anchors.LeftCheek
              formatAnchor "rightCheek" anchors.RightCheek
              formatAnchor "cheekCenter" cheekCenter
              formatAnchor "browCenter" anchors.BrowCenter
              formatAnchor "jaw" anchors.Jaw
              formatAnchor "faceInterior" faceInterior
              formatAnchor "headInterior" headInterior ]
            |> String.concat " "

        writeLine (
            $"RAY_HEAD_PROBE shotSeq={shotSequence} impactSeq={impactSequence} " +
            $"shooter={shooterHandle} target={targetHandle} targetVehicle={targetVehicle} " +
            $"source={formatVector source} impact={formatVector impact} {samples}")


    member _.RecordAimReferenceProbe(
        shotSequence: uint64,
        impactSequence: uint64,
        shooterHandle: int,
        targetHandle: int,
        targetVehicle: int,
        source: Vector3,
        impact: Vector3,
        headWorld: Vector3,
        headFrame: PedBoneFrameMeasurement option,
        headPedLocal: Vector3 option,
        rayPedLocal: Vector3 option,
        headVehicleLocal: Vector3 option,
        rayVehicleLocal: Vector3 option) =

        match tryPointToForwardRay source impact headWorld with
        | None ->
            writeLine (
                $"AIM_REFERENCE_PROBE shotSeq={shotSequence} impactSeq={impactSequence} " +
                $"shooter={shooterHandle} target={targetHandle} targetVehicle={targetVehicle} " +
                "state=unavailable")
        | Some(rayScale, rayClosest, worldDelta, rayDistance) ->
            let headFrameText =
                match headFrame with
                | None ->
                    " headBoneFrame=unavailable"
                | Some frame ->
                    let boneLocalDelta =
                        Vector3(
                            Vector3.Dot(worldDelta, frame.LocalX),
                            Vector3.Dot(worldDelta, frame.LocalY),
                            Vector3.Dot(worldDelta, frame.LocalZ))
                    let originAgreement =
                        Vector3.Distance(frame.Origin, frame.IndexedOrigin)

                    $" headBoneIndex={frame.BoneIndex} " +
                    $"headByTag={formatVector frame.Origin} " +
                    $"headByIndex={formatVector frame.IndexedOrigin} " +
                    $"headMethodDelta={formatSingle originAgreement} " +
                    $"headBoneLocalDelta={formatVector boneLocalDelta}"

            let pedFrameText =
                match headPedLocal, rayPedLocal with
                | Some headLocal, Some rayLocal ->
                    let delta = rayLocal - headLocal
                    $" headPedLocal={formatVector headLocal} " +
                    $"rayPedLocal={formatVector rayLocal} " +
                    $"pedLocalDelta={formatVector delta}"
                | _ ->
                    " pedLocalDelta=unavailable"

            let vehicleFrameText =
                match headVehicleLocal, rayVehicleLocal with
                | Some headLocal, Some rayLocal ->
                    let delta = rayLocal - headLocal
                    $" headVehicleLocal={formatVector headLocal} " +
                    $"rayVehicleLocal={formatVector rayLocal} " +
                    $"vehicleLocalDelta={formatVector delta}"
                | _ ->
                    " vehicleLocalDelta=unavailable"

            writeLine (
                $"AIM_REFERENCE_PROBE shotSeq={shotSequence} impactSeq={impactSequence} " +
                $"shooter={shooterHandle} target={targetHandle} targetVehicle={targetVehicle} " +
                $"source={formatVector source} impact={formatVector impact} " +
                $"head={formatVector headWorld} forwardRayScale={formatSingle rayScale} " +
                $"forwardRayClosest={formatVector rayClosest} " +
                $"forwardRayDistance={formatSingle rayDistance} " +
                $"worldDelta={formatVector worldDelta}" +
                headFrameText +
                pedFrameText +
                vehicleFrameText)

    member _.RecordConfigurationIssue(severity: string, message: string) =
        writeLine $"CONFIG severity={severity} message={message}"

    member _.RecordLifecycle(state: string) =
        writeLine $"LIFECYCLE state={state}"

    interface IDisposable with
        member _.Dispose() =
            lock gate (fun () ->
                if not disposed then
                    disposed <- true
                    match writer with
                    | Some output ->
                        output.Write(DateTime.Now.ToString("O", CultureInfo.InvariantCulture))
                        output.WriteLine(" LIFECYCLE state=STOP")
                        output.Dispose()
                    | None -> ()
                    writer <- None)