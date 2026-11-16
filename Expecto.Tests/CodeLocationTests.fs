module Expecto.CodeLocationTests


module CodeLocationSamples = 


    let testCaseExample = testCase "testCase" <| (fun () -> ())
    let ptestCaseExample = ptestCase "ptestCaseExample" <| (fun () -> ())
    let ftestCaseExample = ftestCase "ftestCaseExample" <| (fun () -> ())

    let testBuilderExample = test "Locate a builder" { ignore () }
    let ptestBuilderExample = ptest "Locate a builder" { ignore () }
    let ftestBuilderExample = ftest "Locate a builder" { ignore () }

    let testParamExamples = List.ofSeq (testParam 5 [
            "t1", (fun _ () -> ())
            "t2", (fun _ () -> ())
        ])

    let testCaseAsyncExample = testCaseAsync "testCaseExample" <| fun () -> async { ignore ()}
    let testCaseWithCancelExample = testCaseWithCancel "testCaseWithCancelExample" <| fun (ct: System.Threading.CancellationToken) -> ()
    
    type Sample = {
        Name : string
        Location : SourceLocation
        Test: Test
    }
    let samplesFilePath = System.IO.Path.Join(__SOURCE_DIRECTORY__, __SOURCE_FILE__)
    let propertyTestSamples : Sample list = [
        { 
            Name = nameof(testProperty); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = testProperty "testProperty" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(ptestProperty); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = ptestProperty "ptestProperty" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(ftestProperty); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = ftestProperty "ftestProperty" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(etestProperty); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = etestProperty (0UL, 0UL, None) "etestProperty" <| fun (i: int) -> () 
        }

        
        { 
            Name = nameof(testPropertyWithConfig); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = testPropertyWithConfig FsCheckConfig.defaultConfig "testPropertyWithConfig" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(ptestPropertyWithConfig); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = ptestPropertyWithConfig FsCheckConfig.defaultConfig "ptestPropertyWithConfig" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(ftestPropertyWithConfig); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = ftestPropertyWithConfig FsCheckConfig.defaultConfig "ftestPropertyWithConfig" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(etestPropertyWithConfig); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = etestPropertyWithConfig (0UL, 0UL, None) FsCheckConfig.defaultConfig "etestPropertyWithConfig" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(testPropertyWithConfigStdGen); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = testPropertyWithConfigStdGen (0UL, 0UL, None) FsCheckConfig.defaultConfig "testPropertyWithConfigStdGen" <| fun (i: int) -> () 
        }


        { 
            Name = nameof(testPropertyWithConfigs); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = testPropertyWithConfigs FsCheckConfig.defaultConfig FsCheckConfig.defaultConfig "testPropertyWithConfigs" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(ptestPropertyWithConfigs); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = ptestPropertyWithConfigs FsCheckConfig.defaultConfig FsCheckConfig.defaultConfig "ptestPropertyWithConfigs" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(ftestPropertyWithConfigs); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = ftestPropertyWithConfigs FsCheckConfig.defaultConfig FsCheckConfig.defaultConfig "ftestPropertyWithConfigs" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(etestPropertyWithConfigs); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = etestPropertyWithConfigs (0UL, 0UL, None) FsCheckConfig.defaultConfig FsCheckConfig.defaultConfig "etestPropertyWithConfigs" <| fun (i: int) -> () 
        }
        { 
            Name = nameof(testPropertyWithConfigsStdGen); 
            Location = { sourcePath = samplesFilePath; lineNumber = (int __LINE__) + 1}; 
            Test = testPropertyWithConfigsStdGen (0UL, 0UL, None) FsCheckConfig.defaultConfig FsCheckConfig.defaultConfig "testPropertyWithConfigsStdGen" <| fun (i: int) -> () 
        }
    ]
   

type LetMeGetTheCurrentAssembly = private Case of unit 

[<Tests>]
let tests = testList "Code Location Tests" [

    let tryGetTestCode (test: Test) : TestCode option =
        let rec recurse (test: Test ) = 
            match test with 
            | TestCase (testCode, _) -> Some testCode
            | TestLabel (_, test, _) -> recurse test
            | _ -> None

        recurse test

    let getTestCode (test: Test) : TestCode = tryGetTestCode test |> Option.defaultWith (fun () -> failwith $"Count not find single TestCode for Test value: {test}")  
    
    let thisAssembly = System.Reflection.Assembly.GetAssembly(typeof<LetMeGetTheCurrentAssembly>)
    let pathToThisFile = System.IO.Path.Combine(__SOURCE_DIRECTORY__, __SOURCE_FILE__)
    

    testList "it can locate the basic test functions" [
        // NOTE: Can't use testTheory because Test doesn't support equality, which is required by the stringify in testTheory
        let inline testLocation testName (sampleTest: Test) (expectedLocation: SourceLocation) =
            test testName {
                let testCode = getTestCode sampleTest 
                let actualLocation = Expecto.Impl.getLocation thisAssembly testCode

                Expect.equal actualLocation expectedLocation ""
            }
        
        testLocation "testCase" CodeLocationSamples.testCaseExample { sourcePath = pathToThisFile; lineNumber = 7 }
        testLocation "ptestCase" CodeLocationSamples.ptestCaseExample { sourcePath = pathToThisFile; lineNumber = 8 }
        testLocation "ftestCase" CodeLocationSamples.ftestCaseExample { sourcePath = pathToThisFile; lineNumber = 9 }

        test "testParam" {
            let testCodeList = CodeLocationSamples.testParamExamples |> List.map getTestCode
            let actualLocations = testCodeList |> List.map (Expecto.Impl.getLocation thisAssembly)
            let expectedLocations = [
                { sourcePath = pathToThisFile; lineNumber = 16 }
                { sourcePath = pathToThisFile; lineNumber = 17 }
            ]
            Expect.equal actualLocations expectedLocations ""
        }

        testLocation "testCaseWithCancel" CodeLocationSamples.testCaseWithCancelExample { sourcePath = pathToThisFile; lineNumber = 21 }
        
        testList "should locate all property tests" [
            yield! CodeLocationSamples.propertyTestSamples |> List.map (fun s -> testLocation s.Name s.Test s.Location) 
        ]

        testLocation "testCaseAsync" CodeLocationSamples.testCaseAsyncExample { sourcePath = pathToThisFile; lineNumber = 20 }
    ]
    
]
