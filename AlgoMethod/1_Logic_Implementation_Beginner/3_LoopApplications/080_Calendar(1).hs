import Text.PrettyPrint.Annotated.HughesPJClass (Pretty(pPrintList))
toDay d = if d > 31 then " " else show d

main = do
    let weeks = [map (+7*b) a | let a = [1..7], b<-[0..5]]
    let mounth = [map toDay a | a<-weeks]
    mapM_ printList mounth
        where printList = putStrLn . unwords

