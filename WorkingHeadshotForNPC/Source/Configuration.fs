namespace PedHeadAim.Source

open System
open System.Collections.Generic
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open StandardJsonConfiguration.Source

[<AllowNullLiteral; Sealed>]
type internal HeadshotUserConfiguration() =
    [<JsonInclude; JsonPropertyName("HeadshotMultiplier")>]
    member val HeadshotMultiplier = 1000.0 with get, set

    [<JsonInclude; JsonPropertyName("AllowBeyond50mHeadshotArchery")>]
    member val AllowBeyond50mHeadshotArchery = true with get, set

    [<JsonInclude; JsonPropertyName("HeadTargetRatio")>]
    member val HeadTargetRatio = 0.75 with get, set

[<Struct>]
type internal HeadshotConfiguration =
    { HeadshotMultiplier: int
      AllowBeyond50mHeadshotArchery: bool
      HeadTargetRatio: single }

[<Struct>]
type internal HeadshotConfigurationLoadResult =
    { Configuration: HeadshotConfiguration
      Issues: JsonConfigurationIssue array }

[<RequireQualifiedAccess>]
module internal Configuration =
    [<Literal>]
    let private PrimaryFileName = "WorkingHeadshotForNPC.json"

    let private policy =
        JsonConfigurationPolicy(
            RecursiveAddons = false,
            PrimaryWriteBack = PrimaryWriteBackMode.MissingOnly,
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
            UnmappedMemberHandling = JsonUnmappedMemberHandling.Disallow,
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

    let private normalizeHeadTargetRatio value =
        if Double.IsFinite(value) && value >= 0.0 && value <= 1.0 then
            float32 value
        else
            0.875f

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
            if not (Double.IsFinite(value.HeadTargetRatio)) ||
               value.HeadTargetRatio < 0.0 ||
               value.HeadTargetRatio > 1.0 then
                issues.Add(
                    JsonConfigurationIssue(
                        JsonConfigurationSeverity.Error,
                        "HeadTargetRatio must be a finite number from 0 through 1."))
        issues.ToArray() :> IReadOnlyList<JsonConfigurationIssue>

    [<Sealed>]
    type private ConfigurationModule() =
        interface IJsonConfigurationModule<HeadshotUserConfiguration> with
            member _.DataType = "WorkingHeadshotForNPC.Configuration"
            member _.CreateDefault() = HeadshotUserConfiguration()
            member _.Merge(_current, incoming) =
                if isNull incoming then HeadshotUserConfiguration() else incoming
            member _.Validate(value) = validate value

    let loadAsync
        (scriptsDirectory: string)
        (cancellationToken: CancellationToken) =
        task {
            ArgumentException.ThrowIfNullOrWhiteSpace(scriptsDirectory)
            let root = Path.GetFullPath(scriptsDirectory)
            let layout = JsonConfigurationLayout(Path.Combine(root, PrimaryFileName))
            let contract = JsonContract<HeadshotUserConfiguration>(Options = createOptions())
            let! loaded =
                StandardJsonConfiguration.LoadAsync<HeadshotUserConfiguration>(
                    layout,
                    ConfigurationModule(),
                    contract,
                    policy,
                    cancellationToken)
            let value =
                if isNull loaded.Value then HeadshotUserConfiguration() else loaded.Value
            return
                { Configuration =
                      { HeadshotMultiplier = normalizeMultiplier value.HeadshotMultiplier
                        AllowBeyond50mHeadshotArchery = value.AllowBeyond50mHeadshotArchery
                        HeadTargetRatio = normalizeHeadTargetRatio value.HeadTargetRatio }
                  Issues = loaded.Issues |> Seq.toArray }
        }