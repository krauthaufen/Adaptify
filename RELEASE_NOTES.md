### 1.3.8
- [MSBuild] A project with model types is no longer rebuilt on every other build: files taken from the cache keep their cache entry
- A changed project, or a changed model file before it, regenerates a cached file
- An unchanged `.g.fs` is not written again and keeps its time
- The project hash covers defines, target and flags (every project regenerates once)
- [adaptify] The tool loads the SDK's own MSBuild instead of shipping one: it works with .NET SDK 10.0.404 again

### 1.3.7
- [adaptify] Added .NET 10 support

### 1.3.6
* List adaptify is now accessible via `[<TreatAsAList>]`  attribute and defaults have not changed here.
* arrays now use cheap equality by default
* added attributes `[<CheapEquals>]`  and `[<DefaultEquals>]` allowing to change equality per record-field
  
### 1.3.5
- Skip C# projects
- Package adaptify tool with MSBuild task
- Updated Ionide for NET 9 support
- Updated FSharp.Compiler.Service
  
### 1.3.4
* added `LocalAdaptify` option to MSBuild task

### 1.3.3
* use partial assembly signature if implementationfile is not available

### 1.3.2
* null exn in Runner (using DeclarationFile without None check) now uses warning instead of error to keep the build running...

### 1.3.1
* fixed null exn in Runner (using DeclarationFile without None check)

### 1.3.0
* passing args via JSON (avoiding command line length problems)

### 1.3.0-prerelease6
* pure XML msbuild integration 5/N

### 1.3.0-prerelease5
* pure XML msbuild integration 4/N

### 1.3.0-prerelease4
* pure XML msbuild integration 3/N

### 1.3.0-prerelease3
* pure XML msbuild integration 2/N

### 1.3.0-prerelease2
* pure XML msbuild integration

### 1.2.0-prerelease1
* dotnet8 support

### 1.1.13
* assembly version fix 3

### 1.1.12
* assembly version fix 2

### 1.1.11
* assembly version fix

### 1.1.10
* net7

### 1.1.9 
* fixed https://github.com/krauthaufen/Adaptify/issues/32

### 1.1.8
* fixed https://github.com/krauthaufen/Adaptify/issues/30

### 1.1.7
* upgraded tool dependencies

### 1.1.6
* upgraded tool dependencies 
* adaptify now only on net6.0

### 1.1.5
* fixed install on osx https://github.com/krauthaufen/Adaptify/issues/28
* potentially fixed occasional msbuild hangs https://github.com/krauthaufen/Adaptify/issues/27


### 1.1.3
* fixed install on osx https://github.com/krauthaufen/Adaptify/issues/28
* potentially fixed occasional msbuild hangs https://github.com/krauthaufen/Adaptify/issues/27

### 1.1.2
* fixed caching bug

### 1.1.1
* merged 1.0.x with 1.1.0 track

### 1.1.0
* updated dependencies and added local-mode

### 1.0.11
* dummy version

### 1.0.10
* support for net5.0/net6.0

### 1.0.9
* fix for f# 6.0 compiler error, see https://github.com/krauthaufen/Adaptify/issues/25

### 1.0.8
* optional flag to overwrite last-write-time for possibly affected files

### 1.0.7
* fixed net472 missing .g files design time 

### 1.0.6
* fixed net472 missing .g files design time 

### 1.0.5
* updated FSharp.Data.Adaptive to 1.2.0

### 1.0.4
* updated FSharp.Data.Adaptive to 1.1.0
* more debug logging info during adaptify tool install and limited number of retries

### 1.0.2
* fixed cache parsing/writing
* guarded `isAutoOpen` access for unknown attribute-types
* respected optional ImplementationFile

### 1.0.1
* added error handling to attribute processing 

### 1.0.0
* stable release
* some debug improvements (using git-tag as version when debugging locally)
* added type-recognizers for `FSharpHashSet` and `FSharpHashMap`

### 0.0.50
* fixed version problems

### 0.0.49
* generated files in temp-folder (fable compatibility)
* removed Reference-WriteTime from Project hash (may cause problems)

### 0.0.48
* COMPlus_DefaultStackSize 8MB

### 0.0.47
* fixed server starup

### 0.0.46
* updated dependencies

### 0.0.45
* guarded more stack overflows

### 0.0.44
* fixed StackOverflow in waitUntilExisting
* adaptify now also built for netcoreapp3.1

### 0.0.43
* CreateNoWindow troubles

### 0.0.42
* fixed visible command line window with NetFramework projects

### 0.0.41
* Adaptify.MSBuild is now a developmentDependency

### 0.0.40
* quick workaround for broken lazy adaptor

### 0.0.39
* netstandard compatibility

### 0.0.38
* OSX v2

### 0.0.37
* OSX attempt

### 0.0.36
* fixes crash for types including types defined in nested classes

### 0.0.35
* fixed lens generation for types with members - only uses record fields now.

### 0.0.34
* fixed option bug when containing IndexList/etc.

### 0.0.33
* different kind of daemon start again

### 0.0.32
* multitargeting adaptify tool

### 0.0.31
* linux daemon fixes

### 0.0.30
* fixed HashMap<_,ModelType> handling for union types
* cancellable MSBuild task

### 0.0.29
* output written to intermediate folder
* caching improvements

### 0.0.28
* preprocessor defines handled correctly
* special logic for DesignTime builds
* Adaptify.runAsync no longer blocking on FSharpChecker

### 0.0.27
* attempt at linux compat 

### 0.0.26
* better server/client implementation

### 0.0.25
* server shutdown improvements

### 0.0.24
* automatic server shutdown when memory large

### 0.0.23
* fixed VS integration problems (called before references built)
* verbose server logs everything now

### 0.0.22
* fixed locking 
* cooperative server shutdown

### 0.0.21
* normalized (full) paths in all project infos

### 0.0.20
* fixed embarrassing relative path error

### 0.0.19
* fixed folder creation

### 0.0.18
* fixed IPC lock

### 0.0.17
* fixed cache files
* added --killserver flag

### 0.0.16
* fixed server exit

### 0.0.15
* IPC improved

### 0.0.14
* fixed tool

### 0.0.13
* server mode working

### 0.0.12
* experimental server mode

### 0.0.11
* fixed shadowing problems with system type names (Object)
* added option (GenerateLenses) to generate aether-compatible lens extensions

### 0.0.10
* shared code between tool and MSBuild
* improved logging
* dotnet tool "adaptify"

### 0.0.9
* fixed compilation for netframework projects
* added clean/rebuild target

### 0.0.8
* fixed caching

### 0.0.7
* building with FSharp.Core 4.6.2 for backwards compat

### 0.0.6
* update FSharp.Data.Adaptive to 0.0.16
* fixed Unpersist members (no longer on Union-Case-Types)

### 0.0.5
* updated FSharp.Data.Adaptive
* removed ChangeableModelMap/List
* improved warning handling (also reported when cached)

### 0.0.4
* updated FSharp.Data.Adaptive

### 0.0.3
* updated FSharp.Data.Adaptive
* improved CList/CMap diffing

### 0.0.2
* generator rewrite

### 0.0.1
* initial version
