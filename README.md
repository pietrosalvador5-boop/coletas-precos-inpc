# Coletas de Preços – Alimentação no Domicílio

Assessoria Econômica | Fecomércio-RS

Coleta semanal automática de preços para o acompanhamento do INPC:

- **Zaffari** e **Pão de Açúcar**: APIs públicas dos sites, todos os produtos ligados aos 150 subitens de alimentação no domicílio (`termos_busca.csv`).
- **Ceasa/RS**: boletim diário de preços de Porto Alegre (primeiro boletim de cada semana; `mapa_ceasa.csv` liga produto → subitem).
- **ANP**: Levantamento de Preços de Combustíveis, preço médio de revenda Brasil.

Página com o botão de download: `index.html` (GitHub Pages).

## Como funciona

O workflow `.github/workflows/coleta.yml` roda toda **segunda-feira às 9h e às 15h** (Brasília) e também pelo botão **Actions → Coleta semanal de preços → Run workflow**:

1. `coleta_zaffari.R` e `coleta_pao_de_acucar.R` → `Base Zaffari/`, `Base Pão de Açúcar/` (uma coleta por dia).
2. `ceasa_coleta.R` → `Base Ceasa/ceasa_AAAA-MM-DD.txt`.
3. `resumo_coletas.R` → ANP (`Base ANP/`) e o Excel `coletas_alimentos_domicilio.xlsx` + `atualizacao.json` (lido pela página).
4. Commit automático dos arquivos novos.

Se alguma fonte falhar, o Excel sai com as demais e o GitHub envia e-mail de falha.

## Ajustes comuns

- **O que entra em cada subitem**: editar `termos_busca.csv` (regras sobre o nome do produto, minúsculas e sem acento).
- **Loja do Pão de Açúcar**: `STORE_ID` no início de `coleta_pao_de_acucar.R`.
- **Produtos do Ceasa**: `mapa_ceasa.csv`.
- **Horário**: linhas `cron` do workflow (em UTC; 12:00 UTC = 9h em Brasília).

Os mesmos scripts rodam na rede da empresa (pasta `Coletas\Coleta automática`) pelo comando `/coleta-semanal`.
