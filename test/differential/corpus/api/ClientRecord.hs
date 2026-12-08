import ShellCheck.AST
import ShellCheck.CFGAnalysis

main :: IO ()
main = do
    let params = CFGParameters
            { cfLastpipe = False
            , cfPipefail = False
            , cfSourceAsBoundary = False
            }
        command = T_Redirecting (Id 6) [] $ T_SimpleCommand (Id 3) []
            [ T_NormalWord (Id 9) [T_Literal (Id 2) "echo"]
            , T_NormalWord (Id 4) [T_DollarBraced (Id 5) False (T_Literal (Id 7) "PIPESTATUS")]
            ]
        ast = T_Script (Id 0) (T_Literal (Id 1) "") [command]
    print $ length $ show $ analyzeControlFlow params ast
