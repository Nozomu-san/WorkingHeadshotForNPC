namespace WorkingHeadshotForNPC.Source

open System
open System.Collections.Generic
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Tasks
open CommunityScriptHookVDotNetCore.Source
open StandardJsonConfiguration.Source

[<AllowNullLiteral; Sealed>]
type internal HeadshotUserConfiguration() =
    [<JsonInclude; JsonPropertyName("LogEnabled")>]
    member val LogEnabled = true with get, set

    [<JsonInclude; JsonPropertyName("Mode")>]
    member val Mode = string DamageMode.OneShotMode with get, set

    [<JsonInclude; JsonPropertyName("AiMultiplier")>]
    member val AiMultiplier = 0.72 with get, set

    [<JsonInclude; JsonPropertyName("HeadshotMultiplier")>]
    member val HeadshotMultiplier = 1000.0 with get, set

    [<JsonInclude; JsonPropertyName("HeadTargetRatio")>]
    member val HeadTargetRatio = 0.825 with get, set

    [<JsonInclude; JsonPropertyName("AllowAlternativeFirepower")>]
    member val AllowAlternativeFirepower = true with get, set

    [<JsonInclude; JsonPropertyName("AllowMaxRangeWhiteList")>]
    member val AllowMaxRangeWhiteList = false with get, set

[<AllowNullLiteral; Sealed>]
type internal MaxRangeWhiteList() =
    [<JsonInclude; JsonPropertyName("Weapons")>]
    member val Weapons: string array = [||] with get, set

[<Struct>]
type internal HeadshotConfiguration =
    { LogEnabled: bool
      Mode: DamageMode
      AiMultiplier: single
      HeadshotMultiplier: int
      HeadTargetRatio: single
      AllowAlternativeFirepower: bool
      WeaponsWithoutMaxRange: Map<uint32, string> }

[<Struct; NoComparison>]
type internal HeadshotConfigurationLoadResult =
    { Configuration: HeadshotConfiguration
      Issues: JsonConfigurationIssue array }

[<RequireQualifiedAccess>]
module internal Configuration =
    [<Literal>]
    let private PrimaryFileName = "WorkingHeadshotForNPC.json"

    [<Literal>]
    let private WhiteListFileName = "IgnoreMaxWeaponRangeList.json"

    let private policy writeBack =
        JsonConfigurationPolicy(
            RecursiveAddons = false,
            PrimaryWriteBack = writeBack,
            StartWithDefault = true,
            MissingProvider = JsonProviderFailureMode.Skip,
            InvalidProvider = JsonProviderFailureMode.Skip,
            UnavailableProvider = JsonProviderFailureMode.Skip,
            MaximumConcurrentFiles = 1,
            FileTimeout = TimeSpan.FromSeconds 5.0,
            MaximumFileBytes = 1024L * 1024L)

    let private createOptions () =
        JsonSerializerOptions(
            JsonSerializerDefaults.General,
            AllowTrailingCommas = true,
            ReadCommentHandling = JsonCommentHandling.Skip,
            WriteIndented = true,
            UnmappedMemberHandling = JsonUnmappedMemberHandling.Skip,
            DefaultIgnoreCondition = JsonIgnoreCondition.Never)

    let private normalizeMultiplier value =
        if not (Double.IsFinite(value)) then
            1000
        else
            let rounded = Math.Round(value, MidpointRounding.AwayFromZero)
            if rounded < 1.0 || rounded > double Int32.MaxValue then
                1000
            else
                int rounded

    let private tryMode (value: string) =
        [ DamageMode.OneShotMode; DamageMode.AftermathMode ]
        |> List.tryFind (fun mode -> (string mode).Equals(value, StringComparison.OrdinalIgnoreCase))

    let private isAiMultiplier value = Double.IsFinite(value) && value > 0.0 && value <= double Int32.MaxValue

    let private isRatio value = value >= 0.0 && value <= 1.0

    let private validate (value: HeadshotUserConfiguration) =
        let issues = ResizeArray<JsonConfigurationIssue>()
        if isNull value then
            issues.Add(
                JsonConfigurationIssue(
                    JsonConfigurationSeverity.Error,
                    "Configuration must be a JSON object."))
        else
            let rounded =
                if Double.IsFinite(value.HeadshotMultiplier) then
                    Math.Round(value.HeadshotMultiplier, MidpointRounding.AwayFromZero)
                else
                    Double.NaN
            if not (Double.IsFinite(rounded)) ||
               rounded < 1.0 ||
               rounded > double Int32.MaxValue then
                issues.Add(
                    JsonConfigurationIssue(
                        JsonConfigurationSeverity.Error,
                        "HeadshotMultiplier must round to an integer from 1 through Int32.MaxValue."))
            let mode = tryMode value.Mode
            if mode.IsNone then
                issues.Add(
                    JsonConfigurationIssue(
                        JsonConfigurationSeverity.Error,
                        "Mode must be OneShotMode or AftermathMode."))
            if mode = Some DamageMode.AftermathMode && not (isAiMultiplier value.AiMultiplier) then
                issues.Add(
                    JsonConfigurationIssue(
                        JsonConfigurationSeverity.Error,
                        "AiMultiplier must be a number above 0. The game uses 0.72."))
            if not (isRatio value.HeadTargetRatio) then
                issues.Add(
                    JsonConfigurationIssue(
                        JsonConfigurationSeverity.Error,
                        "HeadTargetRatio must be a number from 0 (chest) through 1 (head)."))
        issues.ToArray() :> IReadOnlyList<JsonConfigurationIssue>

    [<Sealed>]
    type private ConfigurationModule() =
        interface IJsonConfigurationModule<HeadshotUserConfiguration> with
            member _.DataType = "WorkingHeadshotForNPC.Configuration"
            member _.CreateDefault() = HeadshotUserConfiguration()
            member _.Merge(_current, incoming) =
                if isNull incoming then HeadshotUserConfiguration() else incoming
            member _.Validate(value) = validate value

    let private warn text = JsonConfigurationIssue(JsonConfigurationSeverity.Warning, $"{WhiteListFileName}: {text}")

    let private loadWhiteListAsync root (cancellationToken: CancellationToken) =
        task {
            let! loaded =
                StandardJsonConfiguration.LoadAsync<MaxRangeWhiteList>(
                    JsonConfigurationLayout(Path.Combine(root, WhiteListFileName)),
                    { new IJsonConfigurationModule<MaxRangeWhiteList> with
                        member _.DataType = "WorkingHeadshotForNPC.MaxRangeWhiteList"
                        member _.CreateDefault() = MaxRangeWhiteList()
                        member _.Merge(_current, incoming) = incoming
                        member _.Validate(_value) = [||] },
                    JsonContract<MaxRangeWhiteList>(Options = createOptions()),
                    policy PrimaryWriteBackMode.MissingOnly,
                    cancellationToken)
            let names = if isNull loaded.Value || isNull loaded.Value.Weapons then [] else List.ofArray loaded.Value.Weapons
            let usable, wrong = names |> List.partition WeaponName.isUsable
            return
                Map [ for name in usable -> WeaponName.toHash name, name.ToUpperInvariant() ],
                [ yield! loaded.Issues
                  for name in wrong do warn $"'{name}' is not a weapon name, such as WEAPON_GRENADELAUNCHER." ]
        }

    let loadAsync
        (scriptsDirectory: string)
        (cancellationToken: CancellationToken) =
        task {
            ArgumentException.ThrowIfNullOrWhiteSpace(scriptsDirectory)
            let root = Path.GetFullPath(scriptsDirectory)
            let layout = JsonConfigurationLayout(Path.Combine(root, PrimaryFileName))
            let contract = 
                JsonContract<HeadshotUserConfiguration>(
                    Options = createOptions(),
                    UnavailableKeys = HashSet(if RuntimeFileLog.IsAvailable then [] else [ "LogEnabled" ]))
            let! loaded =
                StandardJsonConfiguration.LoadAsync<HeadshotUserConfiguration>(
                    layout,
                    ConfigurationModule(),
                    contract,
                    policy PrimaryWriteBackMode.Normalize,
                    cancellationToken)
            let value =
                if isNull loaded.Value then HeadshotUserConfiguration() else loaded.Value
            let! whiteList, whiteListIssues =
                if value.AllowMaxRangeWhiteList then loadWhiteListAsync root cancellationToken
                else Task.FromResult((Map.empty, []))
            return
                { Configuration =
                      { LogEnabled = value.LogEnabled
                        Mode = tryMode value.Mode |> Option.defaultValue DamageMode.OneShotMode
                        AiMultiplier = if isAiMultiplier value.AiMultiplier then single value.AiMultiplier else GameValues.NormalAiDamage
                        HeadshotMultiplier = normalizeMultiplier value.HeadshotMultiplier
                        HeadTargetRatio = if isRatio value.HeadTargetRatio then single value.HeadTargetRatio else 0.825f
                        AllowAlternativeFirepower = value.AllowAlternativeFirepower
                        WeaponsWithoutMaxRange = whiteList }
                  Issues = Seq.append loaded.Issues whiteListIssues |> Seq.toArray }
        }