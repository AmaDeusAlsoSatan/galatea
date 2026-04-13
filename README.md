# Galatea

**Galatea** é um gerador procedural simbólico focado na criação de cenários industriais e arquiteturas mecânicas complexas, desenvolvido em **Common Lisp**. 

O projeto utiliza lógica simbólica e algoritmos de colisão para gerar layouts arquitetônicos coerentes, exportando o resultado final em formato **SVG** de alta fidelidade.

![Corridor Example](generated_scene.svg)
*(Exemplo de cena gerada proceduralmente)*

## 🏗️ Estado Atual do Desenvolvimento

Atualmente, o gerador suporta dois arquétipos principais:
1.  **Solitary Tower**: Focado em estruturas verticais massivas com atmosfera de névoa densa.
2.  **Industrial Corridor**: Um cenário complexo com:
    *   **Ponte e Treliças**: Estruturas de suporte articuladas com nós de junção.
    *   **Rede de Tubulação**: Backbone vertical com ramos horizontais e braadeiras, respeitando espaços técnicos.
    *   **Painéis de Malha (Mesh Panels)**: Grades industriais renderizadas com `clipPath` para precisão visual.
    *   **Sistema de Ocupação**: Algoritmo de colisão que evita sobreposição entre infraestrutura técnica (canos) e elementos arquitetônicos (grades).
    *   **Fosso Industrial**: Detalhamento de profundidade com névoa estratificada e linhas técnicas.

## 📁 Estrutura do Projeto

- `main.lisp`: Ponto de entrada que coordena a geração e exportação.
- `generator.lisp`: O "cérebro" do projeto; contém as regras procedurais e lógica de colisão.
- `render.lisp`: Motor de renderização SVG, incluindo sombras projetadas e texturas metálicas.
- `scene.lisp`: Definições das estruturas de dados da cena e mapas de ocupação.
- `primitives.lisp`: Biblioteca de elementos básicos (pontes, torres, cabos, canos).

## 🚀 Como Executar

Certifique-se de ter o **SBCL** (Steel Bank Common Lisp) instalado.

```bash
sbcl --script main.lisp
```

O arquivo `generated_scene.svg` será criado na raiz do diretório.

## 🛠️ Tecnologias
- Common Lisp (SBCL)
- SVG (Standard Vector Graphics)
- Lógica Procedural Simbólica
