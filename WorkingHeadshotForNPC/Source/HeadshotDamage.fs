namespace PedHeadAim.Source

open System

[<RequireQualifiedAccess>]
module internal HeadshotDamage =
    [<Literal>]
    let BulletDamageType = 3

    let tryCalculateAdditionalDamage multiplier (baseDamage: single) =
        if multiplier <= 1 ||
           not (Single.IsFinite(baseDamage)) ||
           baseDamage <= 0.0f then
            None
        else
            let additional = double baseDamage * double (multiplier - 1)
            let rounded = Math.Round(additional, MidpointRounding.AwayFromZero)

            if rounded <= 0.0 then
                None
            elif rounded >= double Int32.MaxValue then
                Some Int32.MaxValue
            else
                Some(int rounded)

    let isHeadBone boneTag =
        boneTag = BoneTag.Head