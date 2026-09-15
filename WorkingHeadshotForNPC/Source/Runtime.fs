namespace PedHeadAim.Source

open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type internal PedHeadAimRuntime(
    entities: IEntityOperations,
    peds: IPedOperations,
    combat: ICombatOperations,
    ballistics: IBallisticOperations,
    weapons: IWeaponOperations,
    damage: IDamageOperations) =

    let aims =
        AimRelationStore(
            entities,
            peds,
            combat,
            ballistics,
            weapons)
    let shots = ShotLedger()

    member _.ObserveAim(event: GunAimedAtEvent) =
        aims.Observe(event)

    member _.ObserveNearMiss(event: GunShotWhizzedByEvent) =
        aims.ObserveNearMiss(event) |> ignore

    member _.ObserveShot(event: GunShotEvent) =
        let shooter = Ped(event.ShooterHandle)
        let player = peds.GetPlayerPed()
        let npcShooter =
            shooter.Value <> 0 &&
            (player.Value = 0 || shooter.Value <> player.Value)

        if npcShooter then
            let mutable combatTarget = Ped(0)
            let hasCombatTarget =
                event.ShooterAddress <> 0UL &&
                combat.TryGetTarget(shooter, &combatTarget)

            let relation =
                if hasCombatTarget then
                    match aims.ObserveShotTarget(event, combatTarget) with
                    | Some value -> Some value
                    | None -> aims.TryGet(shooter)
                else
                    aims.TryGet(shooter)

            let fallbackTarget =
                if hasCombatTarget then
                    Some combatTarget
                else
                    None

            shots.Observe(event, relation, fallbackTarget)

    member _.Advance() =
        aims.Advance()

    member _.ObserveDamage(event: EntityDamageEvent) =
        if event.VictimHandle = 0 ||
           event.CulpritHandle = 0 ||
           event.VictimAddress = 0UL ||
           event.CulpritAddress = 0UL then
            ()
        else
            aims.ConfirmDamageTarget(event) |> ignore
            aims.ObserveThreat(event) |> ignore

            let victim = Ped(event.VictimHandle)
            let mutable boneValue = 0us
            let hasBone =
                peds.TryConsumeLastDamageBone(
                    victim,
                    &boneValue)

            if hasBone then
                let hitBone = BoneTag.ofValue boneValue

                if HeadshotDamage.isHeadBone hitBone then
                    match shots.TryClaim(event) with
                    | Some shot ->
                        let target = victim
                        let mutable weaponDamage = 0.0f
                        let baseDamage =
                            if System.Single.IsFinite(event.BaseDamage) &&
                               event.BaseDamage > 0.0f then
                                Some event.BaseDamage
                            elif shot.WeaponHash <> 0u &&
                                 weapons.TryGetDamage(
                                     shot.WeaponHash,
                                     &weaponDamage,
                                     0u) then
                                Some weaponDamage
                            else
                                None

                        match baseDamage with
                        | Some resolvedBaseDamage ->
                            match HeadshotDamage.tryCalculateAdditionalDamage resolvedBaseDamage with
                            | Some additionalDamage ->
                                damage.ApplyPedHealthDamage(
                                    target,
                                    additionalDamage)

                            | None -> ()
                        | None -> ()
                    | None -> ()

    member _.Clear() =
        aims.Clear()
        shots.Clear()