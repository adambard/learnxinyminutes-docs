---
contributors:
    - ["Malcolm Fell", "http://emarref.net/"]
    - ["Trismegiste", "https://github.com/Trismegiste"]
translators:
    - ["ArabyHost", "https://arabyhost.com"]
---

يشرح هذا المقال PHP 5 وما بعدها.

```php
<?php // يجب أن تُكتب شيفرة PHP داخل وسوم <?php

// إذا كان الملف يحوي شيفرة PHP فقط، فالأفضل حذف وسم الإغلاق
// حتى لا يُطبع شيء بغير قصد

// شرطتان مائلتان تبدآن تعليقًا من سطر واحد

# وكذلك علامة المربّع، لكن // أكثر شيوعًا

/*
     كل ما يقع بين الشرطة المائلة والنجمة
     والنجمة والشرطة المائلة هو تعليق متعدد الأسطر
*/

// استخدم "echo" أو "print" للطباعة
print('Hello '); // تطبع "Hello " من غير سطر جديد

// الأقواس اختيارية مع print و echo
echo "World\n"; // تطبع "World" ثم سطرًا جديدًا
// (يجب أن تنتهي كل تعليمة بفاصلة منقوطة)

// كل ما يقع خارج وسوم <?php يُطبع تلقائيًا
?>
Hello World Again!
<?php
// والسبب أن PHP بدأت تاريخيًا محركَ قوالب


/************************************
 * الأنواع والمتغيرات
 */

// تبدأ المتغيرات بالرمز $
// ويبدأ اسم المتغير الصحيح بحرف أو شرطة سفلية
// يتبعها أي عدد من الحروف أو الأرقام أو الشرطات السفلية

// لا حاجة إلى التصريح بالمتغيرات (ولا يمكن ذلك أصلًا)
// فبمجرد إسناد قيمة تُنشئ PHP المتغير بالنوع المناسب

// القيم المنطقية لا تتأثر بحالة الأحرف
$boolean = true;  // أو TRUE أو True
$boolean = FALSE; // أو false أو False

// الأعداد الصحيحة
$int1 = 12;   // => 12
$int2 = -12;  // => -12
$int3 = 012;  // => 10 (الصفر في البداية يعني عددًا ثمانيًا)
$int4 = 0x0F; // => 15 (البادئة 0x تعني عددًا ست عشريًا)
// كتابة الأعداد الثنائية متاحة منذ PHP 5.4.0
$int5 = 0b11111111; // 255 (البادئة 0b تعني عددًا ثنائيًا)

// الأعداد العشرية (وتُسمى أيضًا doubles)
$float = 1.234;
$float = 1.2e3;
$float = 7E-10;

// حذف متغير
unset($int1);

// العمليات الحسابية
$sum        = 1 + 1; // 2
$difference = 2 - 1; // 1
$product    = 2 * 2; // 4
$quotient   = 2 / 1; // 2

// العمليات الحسابية المختصرة
$number = 0;
$number += 1;      // زيادة $number بمقدار 1
echo $number++;    // تطبع 1 (الزيادة بعد التقييم)
echo ++$number;    // تطبع 3 (الزيادة قبل التقييم)
$number /= $float; // اقسم ثم أسند الناتج إلى $number

// يُفضّل وضع النصوص بين علامتي اقتباس مفردتين
$sgl_quotes = '$String'; // => '$String'

// تجنب علامات الاقتباس المزدوجة إلا لتضمين متغيرات أخرى
$dbl_quotes = "This is a $sgl_quotes."; // => 'This is a $String.'

// لا تُفسَّر المحارف الخاصة إلا داخل علامات الاقتباس المزدوجة
$escaped   = "This contains a \t tab character.";
$unescaped = 'This just contains a slash and a t: \t';

// ضع المتغير بين قوسين معقوفين عند الحاجة
$number = 23;
$apples = "I have {$number} apples to eat.";   // => I have 23 apples to eat.
$oranges = "I have ${number} oranges to eat."; // => I have 23 oranges to eat.
$money = "I have $${number} in the bank.";     // => I have $23 in the bank.

// منذ PHP 5.3 يمكن استخدام nowdoc لنص متعدد الأسطر بلا تفسير
$nowdoc = <<<'END'
Multi line
string
END;

// أما heredoc فتستبدل المتغيرات بقيمها
$heredoc = <<<END
Multi line
$sgl_quotes
END;

// تُدمج النصوص باستخدام النقطة .
echo 'This string ' . 'is concatenated';  // => 'This string is concatenated'

// يمكن تمرير عدة نصوص إلى echo
echo 'Multiple', 'Parameters', 'Valid';  // => 'MultipleParametersValid'


/********************************
 * الثوابت
 */

// يُعرَّف الثابت باستخدام define()
// ولا يمكن تغييره أبدًا أثناء التنفيذ

// يبدأ اسم الثابت الصحيح بحرف أو شرطة سفلية
// يتبعها أي عدد من الحروف أو الأرقام أو الشرطات السفلية
define("FOO", "something");

// للوصول إلى الثابت استخدم اسمه من غير $
echo FOO; // => 'something'
echo 'This outputs ' . FOO;  // => 'This outputs something'



/********************************
 * المصفوفات
 */

// كل المصفوفات في PHP ترابطية (تُسمى hashmap في بعض اللغات)

// تعمل هذه الصيغة مع كل إصدارات PHP
$associative = array('One' => 1, 'Two' => 2, 'Three' => 3);

// أضاف PHP 5.4 صيغة جديدة
$associative = ['One' => 1, 'Two' => 2, 'Three' => 3];

echo $associative['One']; // تطبع 1

// إضافة عنصر إلى مصفوفة ترابطية
$associative['Four'] = 4;

// عند كتابة القيم وحدها تُسند مفاتيح رقمية ضمنيًا
$array = ['One', 'Two', 'Three'];
echo $array[0]; // => "One"

// إضافة عنصر إلى نهاية المصفوفة
$array[] = 'Four';
// أو
array_push($array, 'Five');

// حذف عنصر من المصفوفة
unset($array[3]);

/********************************
 * الإخراج
 */

echo('Hello World!');
// تطبع Hello World! على المخرج القياسي stdout
// وهو صفحة الويب إذا كان التنفيذ عبر المتصفح

print('Hello World!'); // مثل echo تمامًا

// echo و print من بنية اللغة نفسها، فيمكن حذف الأقواس
echo 'Hello World!';
print 'Hello World!';

$paragraph = 'paragraph';

echo 100;        // طباعة قيمة مفردة مباشرة
echo $paragraph; // أو طباعة متغير

// إذا كانت الوسوم القصيرة مفعّلة، أو كان الإصدار PHP 5.4.0
// أو أحدث، يمكنك استخدام صيغة echo المختصرة
?>
<p><?= $paragraph ?></p>
<?php

$x = 1;
$y = 2;
$x = $y; // صار $x يحوي قيمة $y نفسها
$z = &$y;
// صار $z مرجعًا إلى $y، فتغيير قيمة $z
// يغيّر قيمة $y أيضًا، والعكس صحيح
// أما $x فيبقى على القيمة الأصلية للمتغير $y

echo $x; // => 2
echo $z; // => 2
$y = 0;
echo $x; // => 2
echo $z; // => 0

// طباعة نوع المتغير وقيمته
var_dump($z); // تطبع int(0)

// طباعة المتغير بصيغة سهلة القراءة
print_r($array); // => Array ( [0] => One [1] => Two [2] => Three )

/********************************
 * المنطق
 */
$a = 0;
$b = '0';
$c = '1';
$d = '1';

// تُصدر assert تحذيرًا إذا لم يكن وسيطها صحيحًا

// هذه المقارنات صحيحة دائمًا حتى إن اختلفت الأنواع
assert($a == $b); // المساواة
assert($c != $a); // عدم المساواة
assert($c <> $a); // صيغة أخرى لعدم المساواة
assert($a < $c);
assert($c > $b);
assert($a <= $b);
assert($c >= $d);

// لا تكون المقارنات التالية صحيحة إلا إذا تطابقت القيمة والنوع معًا
assert($c === $d);
assert($a !== $d);
assert(1 === '1');
assert(1 !== '1');

// معامل المقارنة الثلاثي "Spaceship" (منذ PHP 7)
// يُرجع 0 إذا تساوت القيمتان
// ويُرجع 1 إذا كانت القيمة اليسرى أكبر
// ويُرجع -1 إذا كانت القيمة اليمنى أكبر

$a = 100;
$b = 1000;

echo $a <=> $a; // 0 لأنهما متساويان
echo $a <=> $b; // -1 لأن $a < $b
echo $b <=> $a; // 1 لأن $b > $a

// يمكن أن تتحول المتغيرات من نوع إلى آخر حسب استخدامها

$integer = 1;
echo $integer + $integer; // => 2

$string = '1';
echo $string + $string; // => 2 (تتحول النصوص إلى أعداد)

$string = 'one';
echo $string + $string; // => 0
// الناتج 0 لأن المعامل + لا يستطيع تحويل النص 'one' إلى عدد

// يمكن استخدام تحويل الأنواع لمعاملة متغير كأنه من نوع آخر

$boolean = (boolean) 1; // => true

$zero = 0;
$boolean = (boolean) $zero; // => false

// وهناك دوال مخصصة لتحويل معظم الأنواع
$integer = 5;
$string = strval($integer);

$var = null; // القيمة الفارغة null


/********************************
 * بنى التحكم
 */

if (true) {
    print 'I get printed';
}

if (false) {
    print 'I don\'t';
} else {
    print 'I get printed';
}

if (false) {
    print 'Does not get printed';
} elseif (true) {
    print 'Does';
}

// المعامل الثلاثي
print (false ? 'Does not get printed' : 'Does');

// اختصار المعامل الثلاثي منذ PHP 5.3
// يكافئ "$x ? $x : 'Does'"
$x = false;
print($x ?: 'Does');

// معامل دمج null منذ PHP 7
$a = null;
$b = 'Does print';
echo $a ?? 'a is not set'; // تطبع 'a is not set'
echo $b ?? 'b is not set'; // تطبع 'Does print'


$x = 0;
if ($x === '0') {
    print 'Does not print';
} elseif ($x == '1') {
    print 'Does not print';
} else {
    print 'Does print';
}



// هذه الصيغة البديلة مفيدة في القوالب
?>

<?php if ($x): ?>
This is displayed if the test is truthy.
<?php else: ?>
This is displayed otherwise.
<?php endif; ?>

<?php

// استخدم switch لتختصر بعض الشروط
switch ($x) {
    case '0':
        print 'Switch does type coercion';
        break; // يجب كتابة break، وإلا انتقل التنفيذ
               // إلى الحالتين 'two' و 'three'
    case 'two':
    case 'three':
        // نفّذ شيئًا إذا كانت القيمة 'two' أو 'three'
        break;
    default:
        // نفّذ شيئًا في الحالة الافتراضية
}

// حلقات while و do...while و for مألوفة على الأرجح
$i = 0;
while ($i < 5) {
    echo $i++;
} // تطبع "01234"

echo "\n";

$i = 0;
do {
    echo $i++;
} while ($i < 5); // تطبع "01234"

echo "\n";

for ($x = 0; $x < 10; $x++) {
    echo $x;
} // تطبع "0123456789"

echo "\n";

$wheels = ['bicycle' => 2, 'car' => 4];

// تمر حلقة foreach على عناصر المصفوفة
foreach ($wheels as $wheel_count) {
    echo $wheel_count;
} // تطبع "24"

echo "\n";

// ويمكن المرور على المفاتيح والقيم معًا
foreach ($wheels as $vehicle => $wheel_count) {
    echo "A $vehicle has $wheel_count wheels";
}

echo "\n";

$i = 0;
while ($i < 5) {
    if ($i === 3) {
        break; // الخروج من حلقة while
    }
    echo $i++;
} // تطبع "012"

for ($i = 0; $i < 5; $i++) {
    if ($i === 3) {
        continue; // تخطّي هذه الدورة من الحلقة
    }
    echo $i;
} // تطبع "0124"


/********************************
 * الدوال
 */

// تُعرَّف الدالة باستخدام "function"
function my_function () {
    return 'Hello';
}

echo my_function(); // => "Hello"

// يبدأ اسم الدالة الصحيح بحرف أو شرطة سفلية
// يتبعها أي عدد من الحروف أو الأرقام أو الشرطات السفلية

function add ($x, $y = 1) { // $y اختياري وقيمته الافتراضية 1
    $result = $x + $y;
    return $result;
}

echo add(4); // => 5
echo add(4, 2); // => 6

// لا يمكن الوصول إلى $result من خارج الدالة
// print $result; // تُصدر تحذيرًا

// منذ PHP 5.3 يمكن تعريف دوال مجهولة الاسم
$inc = function ($x) {
    return $x + 1;
};

echo $inc(2); // => 3

function foo ($x, $y, $z) {
    echo "$x - $y - $z";
}

// يمكن أن تُرجع الدالة دالة أخرى
function bar ($x, $y) {
    // استخدم 'use' لإدخال متغيرات من الخارج
    return function ($z) use ($x, $y) {
        foo($x, $y, $z);
    };
}

$bar = bar('A', 'B');
$bar('C'); // تطبع "A - B - C"

// يمكن استدعاء الدوال المسماة باستخدام نص
$function_name = 'add';
echo $function_name(1, 2); // => 3
// وهذا مفيد لتحديد الدالة المطلوبة برمجيًا أثناء التنفيذ
// أو استخدم
// call_user_func(callable $callback [, $parameter [, ... ]]);


// يمكن الحصول على كل المعاملات الممرَّرة إلى الدالة
function parameters() {
    $numargs = func_num_args();
    if ($numargs > 0) {
        echo func_get_arg(0) . ' | ';
    }
    $args_array = func_get_args();
    foreach ($args_array as $key => $arg) {
        echo $key . ' - ' . $arg . ' | ';
    }
}

parameters('Hello', 'World'); // Hello | 0 - Hello | 1 - World |

// منذ PHP 5.6 يمكن استقبال عدد متغير من الوسطاء
function variable($word, ...$list) {
	echo $word . " || ";
	foreach ($list as $item) {
		echo $item . ' | ';
	}
}

variable("Separate", "Hello", "World"); // Separate || Hello | World |

/********************************
 * تضمين الملفات
 */

<?php
// يجب أن تبدأ شيفرة PHP في الملفات المضمَّنة بوسم الفتح أيضًا

include 'my-file.php';
// صارت شيفرة my-file.php متاحة في النطاق الحالي
// وإذا تعذّر تضمين الملف (لعدم وجوده مثلًا) يصدر تحذير

include_once 'my-file.php';
// إذا كانت شيفرة my-file.php قد ضُمِّنت في مكان آخر فلن تُضمَّن
// مرة ثانية، وهذا يمنع أخطاء تكرار تعريف الأصناف

require 'my-file.php';
require_once 'my-file.php';
// مثل include() تمامًا، لكن require() تسبب خطأ قاتلًا
// إذا تعذّر تضمين الملف

// محتوى الملف my-include.php
<?php

return 'Anything you like.';
// نهاية الملف

// يمكن أن تُرجع include و require قيمة أيضًا
$value = include 'my-include.php';

// تُضمَّن الملفات حسب المسار المحدد، فإن لم يُحدَّد مسار
// فحسب إعداد include_path، فإن لم يوجد الملف فيه
// بحثت include أخيرًا في مجلد السكربت الذي استدعاها
// ثم في مجلد العمل الحالي قبل أن تفشل
/* */

/********************************
 * الأصناف
 */

// تُعرَّف الأصناف بالكلمة المفتاحية class

class MyClass
{
    const MY_CONST      = 'value'; // ثابت

    static $staticVar   = 'static';

    // المتغيرات الساكنة ومدى رؤيتها
    public static $publicStaticVar = 'publicStatic';
    // يمكن الوصول إليه من داخل الصنف فقط
    private static $privateStaticVar = 'privateStatic';
    // يمكن الوصول إليه من الصنف والأصناف المشتقة منه
    protected static $protectedStaticVar = 'protectedStatic';

    // يجب أن تُصرّح الخصائص بمدى رؤيتها
    public $property    = 'public';
    public $instanceProp;
    protected $prot = 'protected'; // متاح للصنف والأصناف المشتقة منه
    private $priv   = 'private';   // متاح داخل الصنف فقط

    // يُنشأ الباني باستخدام __construct
    public function __construct($instanceProp)
    {
        // الوصول إلى متغيرات الكائن يكون عبر $this
        $this->instanceProp = $instanceProp;
    }

    // تُعرَّف التوابع على شكل دوال داخل الصنف
    public function myMethod()
    {
        print 'MyClass';
    }

    // الكلمة المفتاحية final تمنع إعادة تعريف الدالة
    final function youCannotOverrideMe()
    {
    }

    // التوابع السحرية

    // ما يحدث إذا عومل الكائن كأنه نص
    public function __toString()
    {
        return $property;
    }

    // عكس __construct()
    // ويُستدعى عندما لا يبقى أي مرجع إلى الكائن
    public function __destruct()
    {
        print "Destroying";
    }

/*
 * التصريح بخصائص الصنف أو توابعه على أنها static يجعلها متاحة
 * من غير إنشاء كائن من الصنف. ولا يمكن الوصول إلى خاصية static
 * من كائن منشأ (أما التابع الساكن فيمكن الوصول إليه).
 */

    public static function myStaticMethod()
    {
        print 'I am static';
    }
}

// يمكن دائمًا الوصول إلى ثوابت الصنف بشكل ساكن
echo MyClass::MY_CONST;    // => 'value'

echo MyClass::$staticVar;  // => 'static'
MyClass::myStaticMethod(); // => 'I am static'

// تُنشأ الكائنات باستخدام new
$my_class = new MyClass('An instance property');
// الأقواس اختيارية إذا لم تمرر أي وسيط

// الوصول إلى أعضاء الكائن يكون باستخدام ->
echo $my_class->property;     // => "public"
echo $my_class->instanceProp; // => "An instance property"
$my_class->myMethod();        // => "MyClass"

// معامل nullsafe منذ PHP 8
// استخدمه إذا لم تكن متأكدًا من وجود الخاصية أو التابع في $my_class
// ويمكن استخدامه مع معامل دمج null لضمان قيمة مناسبة
echo $my_class->invalid_property // يحدث خطأ
echo $my_class?->invalid_property // => NULL
echo $my_class?->invalid_property ?? "public" // => "public"

// توسيع الأصناف باستخدام "extends"
class MyOtherClass extends MyClass
{
    function printProtectedProperty()
    {
        echo $this->prot;
    }

    // إعادة تعريف تابع
    function myMethod()
    {
        parent::myMethod();
        print ' > MyOtherClass';
    }
}

$my_other_class = new MyOtherClass('Instance prop');
$my_other_class->printProtectedProperty(); // تطبع "protected"
$my_other_class->myMethod();               // تطبع "MyClass > MyOtherClass"

final class YouCannotExtendMe
{
}

// يمكن استخدام "التوابع السحرية" لقراءة الخصائص وضبطها
class MyMapClass
{
    private $property;

    public function __get($key)
    {
        return $this->$key;
    }

    public function __set($key, $value)
    {
        $this->$key = $value;
    }
}

$x = new MyMapClass();
echo $x->property; // تستخدم التابع __get()
$x->property = 'Something'; // تستخدم التابع __set()

// يمكن أن تكون الأصناف مجرّدة (باستخدام abstract)
// أو أن تطبّق واجهات (باستخدام implements)
// وتُعرَّف الواجهة بالكلمة المفتاحية interface

interface InterfaceOne
{
    public function doSomething();
}

interface InterfaceTwo
{
    public function doSomethingElse();
}

// يمكن توسيع الواجهات
interface InterfaceThree extends InterfaceTwo
{
    public function doAnotherContract();
}

abstract class MyAbstractClass implements InterfaceOne
{
    public $x = 'doSomething';
}

class MyConcreteClass extends MyAbstractClass implements InterfaceTwo
{
    public function doSomething()
    {
        echo $x;
    }

    public function doSomethingElse()
    {
        echo 'doSomethingElse';
    }
}


// يمكن أن يطبّق الصنف أكثر من واجهة
class SomeOtherClass implements InterfaceOne, InterfaceTwo
{
    public function doSomething()
    {
        echo 'doSomething';
    }

    public function doSomethingElse()
    {
        echo 'doSomethingElse';
    }
}


/********************************
 * السمات (Traits)
 */

// السمات متاحة منذ PHP 5.4.0 وتُعرَّف باستخدام "trait"

trait MyTrait
{
    public function myTraitMethod()
    {
        print 'I have MyTrait';
    }
}

class MyTraitfulClass
{
    use MyTrait;
}

$cls = new MyTraitfulClass();
$cls->myTraitMethod(); // تطبع "I have MyTrait"


/********************************
 * فضاءات الأسماء
 */

// هذا القسم منفصل لأن تعريف فضاء الأسماء
// يجب أن يكون أول تعليمة في الملف، ولنفترض هنا أن الأمر ليس كذلك

<?php

// توجد الأصناف افتراضيًا في فضاء الأسماء العام
// ويمكن استدعاؤها منه صراحة باستخدام الشرطة المائلة العكسية

$cls = new \MyClass();



// تحديد فضاء أسماء للملف
namespace My\Namespace;

class MyClass
{
}

// (من ملف آخر)
$cls = new My\Namespace\MyClass;

// أو من داخل فضاء أسماء آخر
namespace My\Other\Namespace;

use My\Namespace\MyClass;

$cls = new MyClass();

// أو يمكن إعطاء فضاء الأسماء اسمًا بديلًا

namespace My\Other\Namespace;

use My\Namespace as SomeOtherNamespace;

$cls = new SomeOtherNamespace\MyClass();


/**********************
* الربط الساكن المتأخر
*
*/

class ParentClass
{
    public static function who()
    {
        echo "I'm a " . __CLASS__ . "\n";
    }

    public static function test()
    {
        // تشير self إلى الصنف الذي عُرِّف التابع داخله
        self::who();
        // وتشير static إلى الصنف الذي استُدعي التابع عليه
        static::who();
    }
}

ParentClass::test();
/*
I'm a ParentClass
I'm a ParentClass
*/

class ChildClass extends ParentClass
{
    public static function who()
    {
        echo "But I'm " . __CLASS__ . "\n";
    }
}

ChildClass::test();
/*
I'm a ParentClass
But I'm ChildClass
*/

/**********************
*  الثوابت السحرية
*
*/

// اسم الصنف الحالي، ويجب استخدامه داخل تعريف صنف
echo "Current class name is " . __CLASS__;

// المسار الكامل لمجلد الملف
echo "Current directory is " . __DIR__;

    // الاستخدام المعتاد
    require __DIR__ . '/vendor/autoload.php';

// المسار الكامل للملف
echo "Current file path is " . __FILE__;

// اسم الدالة الحالية
echo "Current function name is " . __FUNCTION__;

// رقم السطر الحالي
echo "Current line number is " . __LINE__;

// اسم التابع الحالي
// ولا يُرجع قيمة إلا داخل تعريف كائن أو سمة
echo "Current method is " . __METHOD__;

// اسم فضاء الأسماء الحالي
echo "Current namespace is " . __NAMESPACE__;

// اسم السمة الحالية
// ولا يُرجع قيمة إلا داخل تعريف كائن أو سمة
echo "Current trait is " . __TRAIT__;

/**********************
*  معالجة الأخطاء
*
*/

// يمكن معالجة الأخطاء ببساطة باستخدام try و catch

try {
    // نفّذ شيئًا
} catch (Exception $e) {
    // عالج الاستثناء
}

// عند استخدام try و catch داخل فضاء أسماء، من المهم الرجوع إلى
// فضاء الأسماء العام، لأن الاستثناءات أصناف، والصنف Exception
// موجود في الفضاء العام. ويكون ذلك بكتابة شرطة مائلة عكسية
// قبل اسم الاستثناء

try {
    // نفّذ شيئًا
} catch (\Exception $e) {
    // عالج الاستثناء
}

// استثناءات مخصصة

class MyException extends Exception {}

try {

    $condition = true;

    if ($condition) {
        throw new MyException('Something just happened');
    }

} catch (MyException $e) {
    // عالج الاستثناء المخصص
}
```

## لمزيد من المعلومات

زُر [التوثيق الرسمي للغة PHP](http://www.php.net/manual/) للرجوع إليه
ولقراءة مشاركات المجتمع.

إذا كنت مهتمًا بأفضل الممارسات الحديثة، فزُر
[PHP The Right Way](http://www.phptherightway.com/).

وهذا درس يشرح أساسيات اللغة وإعداد بيئة البرمجة وتنفيذ بعض المشاريع
العملية:
[Codecourse - PHP Basics](https://www.youtube.com/playlist?list=PLfdtiltiRHWHjTPiFDRdTOPtSyYfz3iLW).

إذا كنت قادمًا من لغة فيها إدارة حزم جيدة، فاطّلع على
[Composer](http://getcomposer.org/).

وللمعايير الشائعة، زُر
[معايير PSR](https://github.com/php-fig/fig-standards)
لدى مجموعة PHP Framework Interoperability Group.
