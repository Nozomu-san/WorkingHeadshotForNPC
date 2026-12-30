namespace WorkingHeadshotForNPC.Source

open System
open Alloc8orStandardNatives.Source
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type internal HeadshotDamage(
    game: IStandardGameOperations,
    timeline: IShotTimeline,
    configuration: HeadshotConfiguration,
    report: string -> unit) =

    let mode = configuration.Mode
    let headshotMultiplier = single configuration.HeadshotMultiplier
    let aiMultiplier = if mode.IsOneShotMode then headshotMultiplier else configuration.AiMultiplier
    let refreshInterval = TimeSpan.FromSeconds 1.0
    let declaration = timeline.DeclareDamageScale(if mode.IsOneShotMode then aiMultiplier else 1.0f)
    let headDeclaration = timeline.DeclareHeadDamageScale(headshotMultiplier)
    let respawnWatch = TimeSpan.FromSeconds 15.0
    let mutable nextRefreshAt = TimeSpan.Zero
    let mutable watchUntil = TimeSpan.Zero
    let mutable multiplied = 0

    let readDamage weapon =
        let mutable amount = 0.0f
        if game.Weapons.TryGetDamage(weapon, &amount) then amount else 0.0f

    member _.IsAftermath = mode.IsAftermathMode

    member _.Describe = $"{mode}, AI damage x{aiMultiplier}"

    member _.Summary =
        if mode.IsOneShotMode then $"{mode}: AI damage x{aiMultiplier}."
        else $"{mode}: AI damage x{aiMultiplier}, {multiplied} head hits multiplied by {headshotMultiplier}."

    member _.HeadHit(shooter: Ped, victim: Ped, weapon: uint32, shot: Shot) =
        if mode.IsAftermathMode && not (game.Weapons.FiresExplosives(shooter, weapon)) && shot.TryClaim($"WorkingHeadshotForNPC.Aftermath.{victim.Value}") then
            if game.Peds.IsLivingHuman(victim) then
                let extra = float (readDamage weapon * aiMultiplier) * float (headshotMultiplier - 1.0f)
                let amount = int (Math.Round(min extra 1000000.0))
                if amount > 0 then
                    multiplied <- multiplied + 1
                    game.Damage.ApplyPedHealthDamage(victim, amount)
                    report $"{victim.Value}: the head hit is multiplied by {headshotMultiplier}, {amount} more damage."
            elif game.Peds.IsHuman(victim) then
                game.Damage.SetPedArmour(victim, 0)

    member _.Apply(now: TimeSpan) =
        if now >= nextRefreshAt then
            nextRefreshAt <- now + refreshInterval
            StandardNatives.SET_AI_WEAPON_DAMAGE_MODIFIER(aiMultiplier)

    member this.PlayerReturned(now: TimeSpan) =
        nextRefreshAt <- now
        watchUntil <- now + respawnWatch
        this.Apply now

    member this.Advance(now: TimeSpan) =
        if now < watchUntil then this.Apply now

    interface IDisposable with
        member _.Dispose() =
            declaration.Dispose()
            headDeclaration.Dispose()
            StandardNatives.RESET_AI_WEAPON_DAMAGE_MODIFIER()