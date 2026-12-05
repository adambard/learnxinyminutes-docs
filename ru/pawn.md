---
translators:
  - - "Сергей Шорохов (подача перевода с ИИ)"
    - "https://github.com/wopox1337"
---

Pawn — C-подобный язык, который встраивают в другие программы.
Компилятор переводит исходник в байткод для виртуальной машины Pawn.
Большинство функций ввода-вывода и взаимодействия с внешним миром
предоставляет сама программа, в которую встроен Pawn.

В этом обзоре используется **AMX Mod X 1.10**, среда выполнения Pawn для
серверов GoldSrc. Ниже полноценный плагин. Сохрани его как `learnpawn.sma`
и выполни `amxxpc learnpawn.sma -iinclude` из каталога `scripting`
AMX Mod X. Компилятор создаст файл `.amxx`. Когда AMX Mod X загрузит
плагин, результаты примеров появятся в консоли сервера.

```pawn
// Инклуд AMX Mod X объявляет функции хоста, в том числе server_print.
#include <amxmodx>

// Pawn может считать перенос строки концом инструкции. Здесь точка
// с запятой обязательна, чтобы оформление было однозначным.
#pragma semicolon 1

#define LABEL_CAPACITY 24
const STARTING_SCORE = 7;

enum RoundState
{
    Round_Waiting,
    Round_Running,
    Round_Complete
};

// enum может задавать имена смещений в массиве. _: оставляет смещения
// без тега. Item задаёт ширину строки, а не тип структуры, как в C.
enum _:Item
{
    ItemName[LABEL_CAPACITY],
    ItemCount
};

new g_Items[][Item] =
{
    { "apple", 2 },
    { "pear", 3 }
};

new g_Rounds;

// Основная единица хранения в Pawn — ячейка (32 бита в AMX Mod X).
// Float: и bool: — теги для проверок компилятора, а не размеры данных.
Float:score_fraction(score, maximum)
{
    if (maximum == 0)
    {
        return 0.0;
    }

    // float() преобразует число. Смена тега не меняет его двоичный вид.
    return float(score) / float(maximum);
}

// Скалярные аргументы передаются по значению, а с & — по ссылке.
add_points(&score, points = 1)
{
    score += points;
}

// Массивы передаются по ссылке, а const запрещает запись.
// Если в объявлении параметра размер не задан, передай длину отдельно.
sum_counts(const counts[], length)
{
    new total;
    for (new i = 0; i < length; i++)
    {
        total += counts[i];
    }
    return total;
}

describe_score(score, output[], max_chars)
{
    // В Pawn выполняется только подходящая ветка switch. break не нужен.
    switch (score)
    {
        case 0: copy(output, max_chars, "empty");
        case 1 .. 4: copy(output, max_chars, "low");
        default: copy(output, max_chars, "ready");
    }
}

// AMX Mod X вызывает эту public-функцию при инициализации плагина.
// Другой хост Pawn может искать main() или иную точку входа.
public plugin_init()
{
    register_plugin("Pawn Tour", "1.0", "Pawn example");
    g_Rounds++;

    new score = STARTING_SCORE;
    add_points(score);
    add_points(score, 2);               // score теперь равен 10

    new Float:fraction = score_fraction(score, 20);
    new bool:is_ready = score >= 10;
    new RoundState:round_state = Round_Running;

    if (is_ready && round_state == Round_Running)
    {
        server_print("Round %d, score fraction %.2f", g_Rounds, fraction);
    }

    new counts[4] = { 2, 4, ... };        // 2, 4, 6, 8 (шаг сохраняется)
    server_print("Sum: %d", sum_counts(counts, sizeof counts));

    // Строка — массив с завершающим нулём. В буфере помещается до
    // 23 символов плюс ноль. charsmax — вспомогательный макрос AMXX.
    new status_text[LABEL_CAPACITY];
    describe_score(score, status_text, charsmax(status_text));
    server_print("Status: %s", status_text);

    for (new i = 0; i < sizeof g_Items; i++)
    {
        server_print("%s: %d", g_Items[i][ItemName], g_Items[i][ItemCount]);
    }

    // В AMXX Pawn ^ — символ экранирования, а ^" даёт двойную кавычку.
    server_print("One ^"quoted^" word");
}
```

Функция с `public` экспортируется, чтобы её мог вызвать хост.
Объявление `native` описывает функцию, реализованную хостом, но само
по себе её не реализует. `forward` заранее объявляет сигнатуру функции.
Функция с `stock` компилируется только при использовании, поэтому такие
функции удобно размещать в инклудах.

Подробнее: [руководство по языку Pawn][pawn-guide] (на английском)
и [справочник API AMX Mod X][amxx-api].

[pawn-guide]: https://www.compuphase.com/pawn/pawn.htm
[amxx-api]: https://www.amxmodx.org/api/
