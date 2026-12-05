---
translators:
  - - "Сергей Шорохов (подача перевода с ИИ)"
    - "https://github.com/wopox1337"
---

Pawn — встраиваемый язык с синтаксисом, похожим на C. Компилятор
превращает исходный код в байткод для виртуальной машины Pawn. За ввод,
вывод и работу с сервером отвечают функции программы, в которую встроен
язык.

Пример ниже — готовый плагин для **AMX Mod X 1.10** на сервере GoldSrc.
Сохрани его как `learnpawn.sma` в папке `scripting` и оттуда запусти
`amxxpc learnpawn.sma -iinclude`. Получится файл `.amxx`. После загрузки
плагина на сервере его сообщения появятся в консоли.

```pawn
// amxmodx.inc объявляет функции AMX Mod X, в том числе server_print.
#include <amxmodx>

// Обычно Pawn позволяет опускать точку с запятой в конце строки.
// Эта директива делает её обязательной.
#pragma semicolon 1

// #define подставляет токены, а #if выбирает код до компиляции.
// Значение по умолчанию нужно, только если STARTING_SCORE ещё не задан.
#if !defined STARTING_SCORE
    #define STARTING_SCORE 7
#endif

#define LABEL_CAPACITY 24
#define DOUBLE(%1) ((%1) * 2)
const MAX_SCORE = DOUBLE(10);

enum RoundState
{
    Round_Waiting,
    Round_Running,
    Round_Complete
};

// В enum можно дать имена смещениям в строке массива. _: убирает тег
// со смещений. Item — размер строки в ячейках, а не тип структуры C.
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
// Теги Float: и bool: помогают компилятору проверять операции.
Float:score_fraction(score, maximum)
{
    if (maximum == 0)
    {
        return 0.0;
    }

    // float() преобразует целое число в Float. Смена тега сама по
    // себе не преобразует значение.
    return float(score) / float(maximum);
}

// Скалярные аргументы передаются по значению, а с & — по ссылке.
add_points(&score, points = 1)
{
    score += points;
}

// Массив передаётся по ссылке. const не даёт функции его менять.
// Если у параметра не указан размер, передай число элементов отдельно.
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
    add_points(score, 2);               // 10 при начальном значении 7

    new Float:fraction = score_fraction(score, MAX_SCORE);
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

    // В строке указываем имя экспортированной функции вместе с @.
    set_task(0.1, "@announce_round");
}

// Префикс @ экспортирует функцию без ключевого слова public.
@announce_round()
{
    server_print("Rounds started: %d", g_Rounds);
}
```

`#include` подключает другой файл. `#define` подставляет текст до
компиляции: `%1` обозначает первый аргумент макроса, вызова функции нет.
`const`, напротив, объявляет именованную константу. Передай компилятору
`STARTING_SCORE=9`, и `#if !defined` пропустит значение по умолчанию.

И `public name()`, и `@name()` экспортируют функцию, но под разными
именами: `name` и `@name`. Если AMX Mod X ждёт колбэк с точным именем,
используй `public`. Например, хост вызывает `plugin_init`, а не
`@plugin_init`.

`native` объявляет функцию, которую реализует хост. `forward` заранее
объявляет сигнатуру. Функция с `stock` попадает в скомпилированный плагин,
только если используется. Это удобно для вспомогательных функций
в подключаемых файлах.

Подробнее: [руководство по языку Pawn][pawn-guide] (на английском)
и [справочник API AMX Mod X][amxx-api].

[pawn-guide]: https://www.compuphase.com/pawn/pawn.htm
[amxx-api]: https://www.amxmodx.org/api/
