# Painel da Parcela Parlamentar: como atualizar

O painel lê dois arquivos em `docs/dados/` e recalcula os percentuais, as variações e os gráficos. Não é preciso mexer no `index.html`, salvo nos textos fixos indicados no fim.

## Uma vez por ano, depois do fechamento do exercício

1. **Extraia do SIOP os totais empenhados por RP.** RP 2 e RP 3 no Poder Executivo; RP 6 a RP 9 no painel de emendas. O caminho completo, que reproduz a série original, é rodar os scripts da pasta `scripts/` com o novo exercício.
2. **Retire as despesas excluídas da série.** O RP 2 não inclui o auxílio emergencial (2020 e 2021) nem a cessão onerosa (2019). Se houver nova despesa extraordinária do mesmo tipo, decida e registre aqui.
3. **Corrija pelo IPCA.** A série está em reais de setembro de 2026. Leve o ano novo a essa mesma base ou corrija todas as linhas para a base nova. Misturar bases não altera muito os percentuais, mas torna os valores em reais incomparáveis.
4. **Acrescente uma linha em `dados/exercicios.csv`**, em R$ bilhões, com ponto decimal:
   `exercicio,executivo_rp2_rp3_bi,rp6_bi,rp7_bi,rp8_bi,rp9_bi`
5. **Atualize `dados/mandatos.csv`.** Some o ano à linha do mandato em curso ou crie uma linha nova. Em ano de troca de presidente no meio do exercício, some mês a mês.
6. **Envie os arquivos ao GitHub.** A página se atualiza em alguns minutos.

## Textos fixos do `index.html` que podem precisar de revisão

- a tabela "Regras que mudaram a parcela";
- a base de preços ("setembro de 2026"), citada duas vezes;
- a seção "Como ler".

## Conferência

Em 2025, o painel deve mostrar 22,3% (todas as emendas), 17,0% (impositivas) e 5,3% (negociadas), como na Tabela 9 da dissertação.
