namespace Adaptify.Tests

open System.IO
open System.Runtime.InteropServices
open System.Threading
open FsUnit
open NUnit.Framework

[<TestFixture>]
module ToolTests =

    let config =
    #if DEBUG
        "Debug"
    #else
        "Release"
    #endif

#if NET8_0
    let netRuntime = 8
#endif

#if NET9_0
    let netRuntime = 9
#endif

#if NET10_0
    let netRuntime = 10
#endif

    let net8Proj =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "Examples", "Net8", "Net8.fsproj")

    let net9Proj =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "Examples", "Net9", "Net9.fsproj")

    let net10Proj =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "Examples", "Net10", "Net10.fsproj")

    let netFrameworkProj =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "Examples", "NetFramework", "NetFramework.fsproj")

    let adaptifyPath =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "..", "bin", config, "dotnet-tool", $"net{netRuntime}.0", "adaptify.dll")

    let globalJsonData =
        sprintf """{ "sdk": { "version": "%d.0.0", "rollForward": "latestFeature" } }""" netRuntime

    module private File =

        let deleteSafe (path: string) =
            try if File.Exists path then File.Delete path
            with _ -> ()

    module private Directory =

        let containsGFiles (directory: string) =
            let files = Directory.EnumerateFiles(directory, "*.g.fs", SearchOption.TopDirectoryOnly)
            not <| Seq.isEmpty files

        let deleteGFiles (directory: string) =
            let files = Directory.EnumerateFiles(directory, "*.g.fs", SearchOption.TopDirectoryOnly)
            for f in files do File.deleteSafe f

    module private Adaptify =

        let run (projectPath: string) =
            let projectDirectory = Path.GetDirectoryName(projectPath)

            // Ionide is really picky about the .NET SDK version, so we have to put an appropriate global.json
            // next to the project file before trying to load it....
            let globalJson = Path.Combine(projectDirectory, "global.json")

            try
                File.WriteAllLines(globalJson, [| globalJsonData |])
                Process.run true None "dotnet" $"{adaptifyPath} --lenses --local --verbose --force \"{projectPath}\"" |> ignore
            finally
                File.deleteSafe globalJson

    // The tests are run once per target framework, in parallel processes. All of them build the same example
    // projects, which share the referenced Library project and the output folder, so only one test may run at
    // a time. The lock file is never deleted: deleting it would let two waiting processes lock different files.
    let private lockFile =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "..", "bin", "tests.lock")

    let mutable private lockStream : FileStream = null

    [<TearDown>]
    let TearDown() =
        if not (isNull lockStream) then
            lockStream.Dispose()
            lockStream <- null

    [<SetUp>]
    let Setup() =
        let mutable waiting = false
        while isNull lockStream do
            try
                lockStream <- new FileStream(lockFile, FileMode.OpenOrCreate, FileAccess.ReadWrite, FileShare.None)
            with :? IOException ->
                if not waiting then
                    waiting <- true
                    printfn $"Waiting to lock '{lockFile}'..."
                Thread.Sleep 400

        Assert.That(net8Proj, Does.Exist)
        Assert.That(net9Proj, Does.Exist)
        Assert.That(net10Proj, Does.Exist)
        Assert.That(netFrameworkProj, Does.Exist)
        Assert.That(adaptifyPath, Does.Exist)

    let private test (projectPath: string) =
        let dir = Path.GetDirectoryName projectPath
        if Directory.containsGFiles dir then
            Assert.Ignore($"Directory '{dir}' contains *.g.fs files.")

        try
            Adaptify.run projectPath
            dir |> Directory.containsGFiles |> should be True
        finally
            Directory.deleteGFiles dir

    [<Test>]
    let ``[Adaptify] NET 8``() =
        test net8Proj

#if NET9_0_OR_GREATER
    [<Test>]
    let ``[Adaptify] NET 9``() =
        test net9Proj
#endif

#if NET10_0_OR_GREATER
    [<Test>]
    let ``[Adaptify] NET 10``() =
        test net10Proj
#endif

    [<Test>]
    let ``[Adaptify] NET Framework``() =
        if not <| RuntimeInformation.IsOSPlatform(OSPlatform.Windows) then
            Assert.Ignore("Windows-only")

        test netFrameworkProj

    module private Build =

        /// Builds the project, with the Adaptify.MSBuild built here, and returns the build's output lines.
        let run (args: string) (projectPath: string) =
            Process.run false None "dotnet" $"build \"{projectPath}\" -c {config} -v:n -nr:false {args}"

        let generates (output: seq<string>) =
            output |> Seq.exists (fun line -> line.Contains "[Adaptify]   gen ")

    let private currentProj =
        match netRuntime with
        | 8 -> net8Proj
        | 9 -> net9Proj
        | _ -> net10Proj

    let private libraryProj =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "Examples", "Library", "Library.fsproj")

    let private intermediate (file: string) =
        Path.Combine(Path.GetDirectoryName currentProj, "obj", config, $"net{netRuntime}.0", file)

    [<Test>]
    let ``[Adaptify.MSBuild] A file taken from the cache stays in the cache``() =
        Build.run "" currentProj |> ignore
        Assert.That(intermediate "Model.g.fs", Does.Exist)
        Build.run "" currentProj |> Build.generates |> should be False
        Build.run "" currentProj |> Build.generates |> should be False

    [<Test>]
    let ``[Adaptify.MSBuild] An unchanged output is not written again``() =
        Build.run "" currentProj |> ignore
        let output = intermediate "Model.g.fs"
        let written = File.GetLastWriteTimeUtc output
        File.Delete(intermediate ".adaptifycache") // so the next build generates every file again
        Build.run "" currentProj |> Build.generates |> should be True
        File.GetLastWriteTimeUtc output |> should equal written

    [<Test>]
    let ``[Adaptify.MSBuild] A changed project generates its files again``() =
        Build.run "" currentProj |> ignore
        Build.run "-p:DefineConstants=ADAPTIFY_TEST" currentProj |> Build.generates |> should be True

    [<Test>]
    let ``[Adaptify.MSBuild] A changed model file generates the model files after it again``() =
        // Library.fs and Model2.fs define model types, in that order
        let first = Path.Combine(Path.GetDirectoryName libraryProj, "Library.fs")
        let original = File.ReadAllBytes first
        Build.run "" libraryProj |> ignore
        try
            File.AppendAllText(first, "\n// changed by a test\n")
            Build.run "" libraryProj
            |> Seq.exists (fun line -> line.Contains "[Adaptify]   gen " && line.Contains "Model2.g.fs")
            |> should be True
        finally
            File.WriteAllBytes(first, original)
