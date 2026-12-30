namespace WorkingHeadshotForNPC.Source

open System
open System.Numerics

[<RequireQualifiedAccess>]
module internal BoneTag =
    [<Literal>]
    let Head = 0x796Eus

    [<Literal>]
    let Chest = 0x60F2us

[<RequireQualifiedAccess>]
type internal DamageMode =
    | OneShotMode
    | AftermathMode

[<RequireQualifiedAccess>]
module internal GameValues =
    [<Literal>]
    let NormalAiDamage = 0.72f

    [<Literal>]
    let NormalFiringRange = 59.0f

    [<Literal>]
    let NormalSeeingRange = 60.0f

    [<Literal>]
    let MeleeDamageType = 2

    [<Literal>]
    let BulletDamageType = 3

    [<Literal>]
    let RangeWithoutLimit = 10000.0f

    [<Literal>]
    let TestWeapon = 0x22D8FE39u

[<RequireQualifiedAccess>]
module internal WeaponName =
    let private add hash (character: char) =
        let sum = hash + uint32 (Char.ToLowerInvariant character)
        let mixed = sum + (sum <<< 10)
        mixed ^^^ (mixed >>> 6)

    let toHash (name: string) =
        let sum = Seq.fold add 0u name
        let mixed = sum + (sum <<< 3)
        let folded = mixed ^^^ (mixed >>> 11)
        folded + (folded <<< 15)

    let isUsable (name: string) =
        not (isNull name) &&
        name.StartsWith("WEAPON_", StringComparison.OrdinalIgnoreCase) &&
        name |> Seq.forall (fun character -> Char.IsAsciiLetterOrDigit character || character = '_')

[<RequireQualifiedAccess>]
module internal Vector =
    let isFinite (value: Vector3) =
        Single.IsFinite(value.X) && Single.IsFinite(value.Y) && Single.IsFinite(value.Z)