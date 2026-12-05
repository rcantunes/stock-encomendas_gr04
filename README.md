# Gestão de Stock e Encomendas

Projeto semestral de Programação Funcional (Haskell) — Grupo GR04.

## Descrição

Sistema que gere o inventário de um armazém e as encomendas de reposição a
fornecedores: sabe que produtos estão abaixo do stock mínimo, quanto falta
pedir a cada fornecedor, quanto custa, e atualiza o stock quando uma
encomenda é recebida.

**Utilizadores:** responsável de armazém / compras de uma pequena empresa.

## Estado do projeto

| Fase | Estado | Conteúdo |
|------|--------|----------|
| 1 | feita (tag `fase1`) | Modelo de dados, funções recursivas, testes, README |
| 2 | **feita (tag `fase2`)** | HOF (map/filter/fold), composição, `Maybe`/`Either`, validação, relatórios, estatísticas |
| 3 | por fazer | Leitura/escrita de ficheiros, parsing, menu, relatório final |

## Funcionalidades (Fase 2)

- Pesquisa de produtos, fornecedores e encomendas (`Maybe`).
- Valor do stock, produtos abaixo do mínimo, valor por categoria, ranking dos produtos de maior valor.
- **Relatório de reposição por fornecedor**: o que pedir, quanto custa, já descontando encomendas pendentes.
- Criar, receber e cancelar encomendas, com erros explícitos (`Either Erro`).
- **Validação de quantidades**: zero, negativas, produto inexistente, encomenda vazia, produto de outro fornecedor.

## Requisitos

- GHC (≥ 9.0) e Cabal (≥ 3.0). Só é usada a biblioteca `base`.

## Compilar e executar

```bash
cabal build
cabal run stock-encomendas     # demonstração
cabal test                     # 80 testes
cabal repl                     # experimentar funções no GHCi
```

Sem Cabal:

```bash
ghc -isrc -outputdir build -o demo app/Main.hs && ./demo
ghc -isrc -outputdir build -o spec test/Spec.hs && ./spec
```

> No Windows, se os acentos aparecerem mal, execute `chcp 65001` antes.

## Estrutura

```
├── README.md
├── cabal.project
├── stock-encomendas.cabal
├── src/
│   ├── Model.hs        tipos do domínio (Produto, Encomenda, Linha, Erro, ...)
│   ├── Domain.hs       lógica pura: pesquisa, agregados, validação, estado
│   ├── Reports.hs      relatórios e estatísticas (puros)
│   └── DadosTeste.hs   dados de demonstração
├── app/Main.hs         demonstração (único módulo com IO)
├── test/Spec.hs        testes
├── data/               ficheiros de dados (Fase 3)
└── docs/
    └── PERGUNTAS_DEFESA.md   respostas às perguntas prováveis
```

## Decisões de modelação

- Preços em **cêntimos** (`Int`), para evitar erros de vírgula flutuante.
- Estado do armazém como valor imutável (`Armazem`): cada operação devolve um novo `Armazem`.
- Uma `Encomenda` tem uma lista de `Linha`; cada `Linha` guarda o **id** de um produto e a quantidade.
- `Maybe` para ausência (pesquisas); `Either Erro` quando o motivo da falha interessa.
- Tipo `Erro` próprio (em vez de `String`), o que permite testar o erro exato.
- Todo o `IO` está em `app/Main.hs`; `Domain` e `Reports` são puros.

## Evolução

### Fase 1 → Fase 2

- Funções recursivas explícitas refatoradas para pipelines com `map`, `filter`, folds e composição.
- `Either String` substituído por `Either Erro`.
- Novo: validação (`validarQuantidade`, `validarLinha`, `validarLinhas`), `criarEncomenda`,
  `Reports.hs` (reposição por fornecedor, valor por categoria, ranking).
- Mais dados de teste e 80 testes (eram 30), incluindo quantidades inválidas.

## Grupo

- Rodrigo Antunes - al2025167557
- Tiago Faria - al2025154737
- José Freitas - al2025167543
