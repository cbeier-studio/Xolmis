# Pesquisadores

O módulo **Pesquisadores** é usado para registrar e gerenciar informações sobre pessoas que participaram da coleta de dados, análise ou qualquer outra atividade relacionada a projetos ornitológicos. Um pesquisador pode ser um assistente de campo, técnico, estudante, professor ou colaborador de uma instituição. Ao documentar pesquisadores, o Xolmis garante que todos os registros sejam devidamente atribuídos, fortalecendo a responsabilidade, a rastreabilidade e a colaboração.

Abra o módulo Pesquisadores no menu principal: **Gestão → Pesquisadores**.

## Adicionando ou editando um pesquisador

![Diálogo de edição de pesquisador](img/edit-person-dialog.png)

Ao criar ou editar um registro de pesquisador, os seguintes campos estão disponíveis:

| Campo | Obrigatório | Descrição |
| --- | --- | --- |
| **Foto de perfil** |  | Foto de perfil opcional da pessoa |
| **Nome** | Sim | Nome completo da pessoa |
| **Citação** | Sim | Forma de citação do nome (usada em relatórios e publicações) |
| **Abreviação** | Sim | Abreviação única usada para digitação rápida e importação de dados |
| **Tratamento** |  | Título ou tratamento: Sr., Sra., Dr., BSc., MSc., PhD, etc. |
| **Gênero** |  | Gênero da pessoa (ele, ela, ele/ela) |
| **Data de nascimento** |  | Data de nascimento, usada para mostrar aniversários |
| **Data de falecimento** |  | Data de falecimento opcional |
| **RG** |  | Número do documento RG (Brasil) – em breve será descontinuado |
| **CPF** |  | Número do documento CPF (Brasil), equivalente ao National ID Card (EUA) |
| **E-mail** |  | Endereço de e-mail pessoal ou profissional |
| **Telefone** |  | Número de telefone fixo |
| **Celular** |  | Número de telefone celular |
| **Código postal** |  | CEP (Brasil) ou ZIP Code (EUA) |
| **Endereço** |  | Endereço postal onde a pessoa reside |
| **Detalhes do endereço** |  | Detalhes complementares como prédio ou número de apartamento |
| **Bairro** |  | Parte da cidade onde a pessoa reside |
| **Município** |  | Município, cidade ou vila |
| **Estado** |  | Estado ou província |
| **País** |  | País de residência |
| **Instituição** |  | Instituição onde a pessoa trabalha |
| **Departamento** |  | Departamento ao qual a pessoa está vinculada |
| **Função** |  | Função da pessoa na instituição/departamento |
| **Lattes** |  | Link do perfil Lattes (sistema brasileiro de currículos acadêmicos) |
| **Orcid** |  | Link do perfil ORCID (identificador internacional de pesquisadores) |
| **X (Twitter)** |  | Nome de perfil no X (antigo Twitter) |
| **Instagram** |  | Nome de perfil no Instagram |
| **Website** |  | Endereço de site pessoal ou profissional |
| **Notas** |  | Qualquer outra informação sobre a pessoa |

Use os botões ao lado da foto de perfil para adicioná-la, alterá-la ou removê-la. A foto é salva no banco de dados ao salvar o pesquisador; cancelar descarta a alteração.

## Boas práticas

- **Use formas de citação consistentes**: garanta que os nomes estejam padronizados para relatórios e publicações.  
- **Atribua abreviações únicas**: abreviações são essenciais para entrada rápida de dados e importações; evite duplicações.  
- **Mantenha as informações de contato atualizadas**: pesquisadores podem mudar de instituição, e-mail ou telefone.  
- **Relacione dados institucionais**: sempre conecte pesquisadores às suas instituições para melhor rastreabilidade.  
- **Registre identificadores (ORCID, Lattes)**: facilita a integração com plataformas acadêmicas e científicas.  
- **Use notas para contexto**: adicione detalhes como áreas de especialização, experiência de campo ou colaborações.  

## Relação com outros módulos

Os pesquisadores estão interligados a várias partes do Xolmis:

- **[Observações](sightings.md), [Capturas](captures.md) e [Ninhos](nests.md)** – Registros são atribuídos aos pesquisadores que coletaram os dados.  
- **[Projetos](projects.md)** – Pesquisadores são vinculados a projetos como participantes ou coordenadores.  
- **[Instituições](institutions.md)** – Pesquisadores são afiliados a instituições, fortalecendo o contexto organizacional.  
- **[Relatórios](print-data.md)** – Citações e abreviações são usadas em relatórios e exportações gerados.  

Ao gerenciar pesquisadores no Xolmis, as equipes garantem que as contribuições sejam devidamente documentadas, promovendo colaboração e reconhecimento na pesquisa ornitológica.

## Exemplo de fluxo de trabalho

1. Adicione uma nova pesquisadora (*Maria Silva*) com seus perfis ORCID e Lattes.  
2. Relacione-a à sua instituição (*Universidade Federal de Pelotas*) e departamento (*Biologia*).  
3. Atribua-a como observadora em um **registro de Observação** e como anilhadora em um **registro de Captura**.  
4. Gere um relatório onde seu nome apareça no formato de citação (*Silva, M.*).  

Esse fluxo de trabalho demonstra como os registros de pesquisadores fornecem **rastreabilidade, consistência e atribuição adequada** em todo o banco de dados.