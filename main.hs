import System.Process (system)

mediaAritimeticaSimples :: [Double] -> Double
mediaAritimeticaSimples [] = 0 --eu sei que isso não é o mais correto, porém ainda estou estudando Haskell
mediaAritimeticaSimples valores = sum valores / fromIntegral (length valores)

desvioMedio :: [Double] -> Double
desvioMedio [] = 0
desvioMedio valores  = sum [abs (x - m) | x <- valores] / fromIntegral (length valores)
  where
    m = mediaAritimeticaSimples valores

variancia :: [Double] -> Double
variancia [] = 0
variancia valores = sum [(x - m)^2 | x <- valores] / fromIntegral (length valores)
  where
    m = mediaAritimeticaSimples valores

desvioPadrao :: [Double] -> Double
desvioPadrao [] = 0
desvioPadrao valores = sqrt(variancia valores)




main :: IO ()
main = do
    clear
    putStrLn "Digite um conjunto de valores (por favor). Ex.: [1,2,3]"
    putStr "||"
    aux <- readLn :: IO [Double]
    let valores = map (\x -> x + 0) aux

    putStr "Media: "
    print(mediaAritimeticaSimples valores)

    putStr "Desvio Médio: "
    print(desvioMedio valores)

    putStr "Vâriancia: "
    print(variancia valores)

    putStr "Desvio Padrão: "
    print(desvioPadrao valores)

    

clear :: IO ()
clear = system "cls || clear" >> return ()