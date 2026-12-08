import ShellCheck.CFG
import ShellCheck.CFGAnalysis (analyzeControlFlow)
import ShellCheck.AST

main = do
    let params = CFGParameters False False False
        ast = T_Script (Id 0) (T_Literal (Id 1) "") []
    print $ length $ show $ analyzeControlFlow params ast
