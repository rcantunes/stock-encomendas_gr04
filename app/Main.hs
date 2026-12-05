module Main (main) where

import Model
import Domain
import Reports
import DadosTeste

main :: IO ()
main = do
  let a = armazemExemplo

  secao "1. Como a Linha liga encomenda a produto"
  mapM_ (putStrLn . formatarEncomenda (produtos a)) (encomendas a)

  secao "2. Estatísticas de stock"
  putStrLn ("Valor total: " ++ formatarEuros (valorStock (produtos a)))
  mapM_ (\(c, v) -> putStrLn ("  " ++ show c ++ ": " ++ formatarEuros v))
        (valorPorCategoria (produtos a))
  putStrLn "Top 3 produtos por valor em stock:"
  mapM_ (\p -> putStrLn ("  " ++ prodNome p ++ " - " ++ formatarEuros (valorProduto p)))
        (topProdutosPorValor 3 (produtos a))

  secao "3. Relatório de reposição por fornecedor"
  putStr (formatarRelatorio (relatorioReposicao a))

  secao "4. Receber a encomenda 1 duas vezes (Right e Left)"
  let r1 = receberEncomenda 1 a
  putStrLn ("1.ª vez: " ++ etiqueta r1)
  case r1 of
    Left e   -> putStrLn ("  " ++ descreverErro e)
    Right a1 -> do
      putStrLn ("  Stock do produto 2: " ++ stockDe 2 a ++ " -> " ++ stockDe 2 a1)
      let r2 = receberEncomenda 1 a1
      putStrLn ("2.ª vez: " ++ etiqueta r2)
      putStrLn ("  " ++ erroDe r2)

  secao "5. Quantidades inválidas"
  mapM_ (\ls -> putStrLn (show ls ++ "\n  " ++ erroDe (criarEncomenda 3 ls a)))
        [ [Linha 6 0], [Linha 6 (-5)], [], [Linha 99 1], [Linha 1 5] ]

  secao "6. Criar encomenda válida e ver o relatório atualizado"
  case criarEncomenda 2 [Linha 7 8] a of
    Left e   -> putStrLn ("  " ++ descreverErro e)
    Right a2 -> putStr (formatarRelatorio (relatorioReposicao a2))

secao :: String -> IO ()
secao t = putStrLn ("\n== " ++ t ++ " ==")

-- | Mostra se o resultado é Left ou Right.
etiqueta :: Either Erro a -> String
etiqueta (Left e)  = "Left  (" ++ show e ++ ")"
etiqueta (Right _) = "Right (novo armazém)"

erroDe :: Either Erro a -> String
erroDe = either descreverErro (const "sem erro")

stockDe :: ProdutoId -> Armazem -> String
stockDe i x = maybe "?" (show . prodStock) (procurarProduto i (produtos x))
