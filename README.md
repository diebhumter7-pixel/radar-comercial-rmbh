# Radar Comercial RMBH

Sistema automático de inteligência comercial para marmoraria nos 34 municípios da Região Metropolitana de Belo Horizonte.
Coleta dados públicos oficiais, cruza obras, licitações e empresas e entrega tudo na planilha Google "Radar Comercial RMBH".

## Abas da planilha
| Aba | Conteúdo | Atualização |
|---|---|---|
| Painel | Totais e top 10 (fórmulas) | ao abrir |
| Oportunidades | Licitações do PNCP ligadas a obra/pedra, ICO, prazo, link, vencedor | diária (Apps Script) |
| Obras | Obras privadas licenciadas em BH (PBH), estágio, ICO, responsável provável | dia 17 |
| Empresas | Empresas ativas da RMBH (Receita/CNPJ) com contato, obras ligadas e licitações ganhas | dia 21 |
| Dicionário | O que tem em cada aba e as chaves de cruzamento (CNPJ 14 dígitos) | manual |

## Automação
- `scripts/cnpj.R` + `.github/workflows/cnpj.yml`: base de CNPJ da Receita, filtrada (dia 20).
- `scripts/pbh.R` + `scripts/cno.R` + `.github/workflows/pbh.yml`: alvarás da PBH via API oficial, CNO (quando disponível), cruzamento obra x empresa e ICO das obras (dia 16).
- Robô Apps Script (projeto "Radar Comercial RMBH - robo"): coleta PNCP de hora em hora, vencedores, importa CSVs do GitHub, ligações entre abas (diário 5h) e resumo semanal por e-mail (segunda 7h).
- `docs/fontes.csv`: inventário de fontes (ativas, indisponíveis, avaliadas, bloqueadas).

## ICO (0 a 100)
- Licitações: relevância 40, valor 20, proximidade de Vespasiano 20, prazo 20.
- Obras: compatibilidade 30, estágio 25, empresa identificada 15, tamanho 20, atualidade 10.
Nota alta = prioridade de contato, não garantia de compra.

## Regras
Só dados públicos e canais oficiais; nada de contornar bloqueio, login ou CAPTCHA. Conector que roda e traz zero registros é falha.
Contatos são para abordagem comercial individual (B2B), não para disparo em massa (LGPD).
