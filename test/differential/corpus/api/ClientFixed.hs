import ShellCheck.AST
import ShellCheck.CFGAnalysis

main :: IO ()
main = do
    let params = CFGParameters
            { cfLastpipe = False
            , cfPipefail = False
            , cfSourceAsBoundary = False
            }
        ast = T_Script (Id 0) (T_Literal (Id 1) "") []
    print $ maybe False stateIsReachable $
        getIncomingState (analyzeControlFlow params ast) (Id 0)
