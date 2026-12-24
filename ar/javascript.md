---
contributors:
    - ["Leigh Brenecki", "https://leigh.net.au"]
    - ["Ariel Krakowski", "http://www.learneroo.com"]
translators:
    - ["ArabyBot", "https://arabybot.com"]
---

أنشأ Brendan Eich لغة JavaScript في شركة Netscape عام 1995. كان الهدف منها
في الأصل أن تكون لغة برمجة نصية بسيطة للمواقع، تُكمل Java المستخدمة في
تطبيقات الويب الأكثر تعقيدًا، لكن اندماجها القوي مع صفحات الويب ودعمها المدمج
في المتصفحات جعلاها أكثر انتشارًا من Java في واجهات الويب.

ولا تقتصر JavaScript على المتصفحات، فمشروع Node.js الذي يوفّر بيئة تشغيل
مستقلة لمحرك V8 الخاص بمتصفح Google Chrome يزداد انتشارًا يومًا بعد يوم.

صياغة JavaScript تشبه لغة C، فإذا سبق لك استخدام C أو Java فستجد كثيرًا من
الصياغة الأساسية مألوفًا. ورغم ذلك، ورغم تشابه الاسمين، فإن نموذج الكائنات في
JavaScript يختلف كثيرًا عن نموذج Java.

```js
// تبدأ التعليقات ذات السطر الواحد بشرطتين مائلتين
/* تبدأ التعليقات متعددة الأسطر بشرطة مائلة ثم نجمة
   وتنتهي بنجمة ثم شرطة مائلة */

// يمكن إنهاء التعليمات بفاصلة منقوطة ;
doStuff();

// لكن ذلك غير إلزامي، لأن الفواصل المنقوطة تُضاف تلقائيًا
// عند كل سطر جديد، إلا في حالات معينة
doStuff()

// ولأن تلك الحالات قد تسبب نتائج غير متوقعة
// سنستمر في استخدام الفواصل المنقوطة في هذا الدليل

///////////////////////////////////
// 1. الأعداد والنصوص والمعاملات

// في JavaScript نوع واحد للأعداد (وهو double بطول 64 بت وفق IEEE 754)
// وللنوع double جزء كسري من 52 بت، وهو يكفي لتخزين
// الأعداد الصحيحة بدقة حتى 9✕10¹⁵ تقريبًا
3; // = 3
1.5; // = 1.5

// تعمل العمليات الحسابية الأساسية كما تتوقع
1 + 1; // = 2
0.1 + 0.2; // = 0.30000000000000004
8 - 1; // = 7
10 * 2; // = 20
35 / 5; // = 7

// ومنها القسمة غير الصحيحة
5 / 2; // = 2.5

// وباقي القسمة
10 % 2; // = 0
30 % 4; // = 2
18.5 % 7; // = 4.5

// تعمل العمليات على مستوى البت أيضًا، وعند إجرائها يتحول العدد
// إلى عدد صحيح بإشارة لا يزيد على 32 بت
1 << 2; // = 4

// تتحدد الأولوية باستخدام الأقواس
(1 + 3) * 2; // = 8

// توجد ثلاث قيم خاصة ليست أعدادًا حقيقية
Infinity; // ناتج 1/0 مثلًا
-Infinity; // ناتج -1/0 مثلًا
NaN; // ناتج 0/0 مثلًا، وهي اختصار 'Not a Number'

// وهناك أيضًا النوع المنطقي
true;
false;

// تُنشأ النصوص باستخدام ' أو "
'abc';
"Hello, world";

// النفي يستخدم الرمز !
!true; // = false
!false; // = true

// المساواة ===
1 === 1; // = true
2 === 1; // = false

// عدم المساواة !==
1 !== 1; // = false
2 !== 1; // = true

// مقارنات أخرى
1 < 10; // = true
1 > 10; // = false
2 <= 2; // = true
2 >= 2; // = true

// تُدمج النصوص باستخدام +
"Hello " + "world!"; // = "Hello world!"

// وهذا يعمل مع غير النصوص أيضًا
"1, 2, " + 3; // = "1, 2, 3"
"Hello " + ["world", "!"]; // = "Hello world,!"

// وقد يؤدي أحيانًا إلى سلوك غريب
13 + !0; // 14
"13" + !0; // '13true'

// وتُقارن النصوص باستخدام < و >
"a" < "b"; // = true

// يحدث تحويل للأنواع عند المقارنة بعلامتي مساواة
"5" == 5; // = true
null == undefined; // = true

// إلا إذا استخدمت ===
"5" === 5; // = false
null === undefined; // = false

// يمكن الوصول إلى محارف النص باستخدام `charAt`
"This is a string".charAt(0);  // = 'T'

// أو استخدم `substring` للحصول على أجزاء أكبر
"Hello world".substring(0, 5); // = "Hello"

// `length` خاصية وليست دالة، فلا تستخدم ()
"Hello".length; // = 5

// وهناك أيضًا `null` و `undefined`
null;      // للدلالة على غياب القيمة عن قصد
undefined; // للدلالة على أن القيمة غير موجودة حاليًا
           // (مع أن `undefined` قيمة في حد ذاتها)

// القيم false و null و undefined و NaN و 0 و "" تُعامل على أنها خاطئة
// وكل ما عداها يُعامل على أنه صحيح
// لاحظ أن 0 خاطئة و "0" صحيحة، مع أن 0 == "0"

///////////////////////////////////
// 2. المتغيرات والمصفوفات والكائنات

// تُعرَّف المتغيرات بالكلمة المفتاحية `var`
// والأنواع في JavaScript ديناميكية، فلا حاجة إلى تحديد النوع
// ويكون الإسناد بعلامة `=` واحدة
var someVar = 5;

// إذا حذفت الكلمة var فلن يظهر خطأ
someOtherVar = 10;

// لكن المتغير يُنشأ في النطاق العام
// وليس في النطاق الذي عرّفته فيه

// المتغيرات المعرّفة من غير قيمة تكون قيمتها undefined
var someThirdVar; // = undefined

// لتعريف أكثر من متغير دفعة واحدة، استخدم الفاصلة
var someFourthVar = 2, someFifthVar = 4;

// هناك صيغة مختصرة لإجراء العمليات الحسابية على المتغيرات
someVar += 5; // تكافئ someVar = someVar + 5; وصارت القيمة 10
someVar *= 10; // صارت القيمة 100

// وصيغة أقصر منها لإضافة 1 أو طرحه
someVar++; // صارت القيمة 101
someVar--; // عادت القيمة إلى 100

// المصفوفات قوائم مرتبة من القيم من أي نوع
var myArray = ["Hello", 45, true];

// يمكن الوصول إلى عناصرها باستخدام الأقواس المربعة
// ويبدأ ترقيم العناصر من الصفر
myArray[1]; // = 45

// المصفوفات قابلة للتعديل وطولها متغير
myArray.push("World");
myArray.length; // = 4

// إضافة عنصر أو تعديله في موضع محدد
myArray[3] = "Hello";

// إضافة عنصر أو حذفه من أول المصفوفة أو آخرها
myArray.unshift(3); // إضافة عنصر في البداية
someVar = myArray.shift(); // حذف العنصر الأول وإرجاعه
myArray.push(3); // إضافة عنصر في النهاية
someVar = myArray.pop(); // حذف العنصر الأخير وإرجاعه

// دمج كل عناصر المصفوفة بفاصلة منقوطة
var myArray0 = [32,false,"js",12,56,90];
myArray0.join(";"); // = "32;false;js;12;56;90"

// الحصول على العناصر من الموضع 1 (مشمول) إلى 4 (غير مشمول)
myArray0.slice(1,4); // = [false,"js",12]

// حذف 4 عناصر بدءًا من الموضع 2 وإدراج ثلاثة نصوص مكانها
// "hi" و "wr" و "ld" مع إرجاع العناصر المحذوفة
myArray0.splice(2,4,"hi","wr","ld"); // = ["js",12,56,90]
// myArray0 === [32,false,"hi","wr","ld"]

// كائنات JavaScript تشبه "القواميس" أو "الخرائط" في لغات أخرى
// وهي مجموعة غير مرتبة من أزواج المفاتيح والقيم
var myObj = {key1: "Hello", key2: "World"};

// المفاتيح نصوص، لكن علامات الاقتباس غير لازمة
// إذا كان المفتاح اسمًا صحيحًا في JavaScript، والقيم من أي نوع
var myObj = {myKey: "myValue", "my other key": 4};

// يمكن الوصول إلى خصائص الكائن بالأقواس المربعة أيضًا
myObj["my other key"]; // = 4

// أو باستخدام النقطة، بشرط أن يكون المفتاح اسمًا صحيحًا
myObj.myKey; // = "myValue"

// الكائنات قابلة للتعديل، فيمكن تغيير القيم وإضافة مفاتيح جديدة
myObj.myThirdKey = true;

// إذا حاولت الوصول إلى قيمة غير موجودة فستحصل على undefined
myObj.myFourthKey; // = undefined

///////////////////////////////////
// 3. المنطق وبنى التحكم

// تعمل بنية `if` كما تتوقع
var count = 1;
if (count == 3){
    // تُنفَّذ إذا كانت قيمة count تساوي 3
} else if (count == 4){
    // تُنفَّذ إذا كانت قيمة count تساوي 4
} else {
    // تُنفَّذ إذا لم تكن 3 ولا 4
}

// وكذلك `while`
while (true){
    // حلقة لا نهائية
}

// تشبه حلقة do-while حلقة while، لكنها تُنفَّذ مرة واحدة على الأقل
var input;
do {
    input = getInput();
} while (!isValid(input));

// حلقة `for` كما في C و Java
// التهيئة، ثم شرط الاستمرار، ثم التكرار
for (var i = 0; i < 5; i++){
    // تُنفَّذ 5 مرات
}

// الخروج من الحلقات المسماة يشبه Java
outer:
for (var i = 0; i < 10; i++) {
    for (var j = 0; j < 10; j++) {
        if (i == 5 && j ==5) {
            break outer;
            // يخرج من الحلقة الخارجية وليس من الداخلية فقط
        }
    }
}

// تمر تعليمة for/in على خصائص الكائن
var description = "";
var person = {fname:"Paul", lname:"Ken", age:18};
for (var x in person){
    description += person[x] + " ";
} // description = 'Paul Ken 18 '

// تمر تعليمة for/of على الكائنات القابلة للتكرار
// ومنها الأنواع المدمجة String و Array و TypedArray و Map و Set
// والكائنات الشبيهة بالمصفوفات مثل arguments و NodeList
// والكائنات القابلة للتكرار التي يعرّفها المستخدم
var myPets = "";
var pets = ["cat", "dog", "hamster", "hedgehog"];
for (var pet of pets){
    myPets += pet + " ";
} // myPets = 'cat dog hamster hedgehog '

// && تعني "و" المنطقية، و || تعني "أو" المنطقية
if (house.size == "big" && house.colour == "blue"){
    house.contains = "bear";
}
if (colour == "red" || colour == "blue"){
    // قيمة colour إما red أو blue
}

// يتوقف تقييم && و || عند أول نتيجة حاسمة، وهذا مفيد للقيم الافتراضية
var name = otherName || "default";

// تتحقق تعليمة `switch` من المساواة باستخدام `===`
// استخدم 'break' بعد كل حالة
// وإلا نُفِّذت الحالات التالية للحالة الصحيحة أيضًا
grade = 'B';
switch (grade) {
  case 'A':
    console.log("Great job");
    break;
  case 'B':
    console.log("OK job");
    break;
  case 'C':
    console.log("You can do better");
    break;
  default:
    console.log("Oy vey");
    break;
}


///////////////////////////////////
// 4. الدوال والنطاق والإغلاقات

// تُعرَّف دوال JavaScript بالكلمة المفتاحية `function`
function myFunction(thing){
    return thing.toUpperCase();
}
myFunction("foo"); // = "FOO"

// لاحظ أن القيمة المُرجَعة يجب أن تبدأ على سطر `return` نفسه
// وإلا أرجعت الدالة `undefined` دائمًا بسبب الإضافة التلقائية
// للفاصلة المنقوطة، فانتبه لذلك عند استخدام أسلوب Allman
function myFunction(){
    return // <- تُضاف الفاصلة المنقوطة هنا تلقائيًا
    {thisIsAn: 'object literal'};
}
myFunction(); // = undefined

// الدوال في JavaScript كائنات من الدرجة الأولى، فيمكن إسنادها
// إلى متغيرات بأسماء مختلفة وتمريرها وسيطًا إلى دوال أخرى
// كما يحدث مثلًا عند تحديد معالج حدث
function myFunction(){
    // ستُنفَّذ هذه الشيفرة بعد 5 ثوانٍ
}
setTimeout(myFunction, 5000);
// ملاحظة: الدالة setTimeout ليست جزءًا من لغة JavaScript
// بل توفّرها المتصفحات و Node.js

// ومن الدوال التي توفّرها المتصفحات أيضًا setInterval
function myFunction(){
    // ستُنفَّذ هذه الشيفرة كل 5 ثوانٍ
}
setInterval(myFunction, 5000);

// لا يلزم حتى أن يكون للدالة اسم، فيمكنك كتابة دالة مجهولة الاسم
// مباشرة ضمن وسطاء دالة أخرى
setTimeout(function(){
    // ستُنفَّذ هذه الشيفرة بعد 5 ثوانٍ
}, 5000);

// النطاق في JavaScript على مستوى الدالة، فلكل دالة نطاقها
// أما الكتل الأخرى فليس لها نطاق خاص
if (true){
    var i = 5;
}
i; // = 5 وليست undefined كما هو متوقع في لغات نطاقها الكتلة

// أدى ذلك إلى نمط شائع هو "دوال مجهولة الاسم تُنفَّذ فورًا"
// وهي تمنع تسرب المتغيرات المؤقتة إلى النطاق العام
(function(){
    var temporary = 5;
    // يمكن الوصول إلى النطاق العام بالإسناد إلى "الكائن العام"
    // وهو في المتصفح دائمًا `window`، وقد يختلف اسمه
    // في البيئات الأخرى مثل Node.js
    window.permanent = 10;
})();
temporary; // تُصدر خطأ ReferenceError
permanent; // = 10

// الإغلاقات من أقوى مزايا JavaScript، فإذا عُرِّفت دالة داخل أخرى
// ظلّت الدالة الداخلية قادرة على الوصول إلى كل متغيرات
// الدالة الخارجية، حتى بعد انتهاء الخارجية
function sayHelloInFiveSeconds(name){
    var prompt = "Hello, " + name + "!";
    // توضع الدوال الداخلية في النطاق المحلي افتراضيًا
    // كأنها عُرِّفت باستخدام `var`
    function inner(){
        alert(prompt);
    }
    setTimeout(inner, 5000);
    // الدالة setTimeout غير متزامنة، لذا تنتهي الدالة
    // sayHelloInFiveSeconds فورًا، ثم تستدعي setTimeout الدالة inner
    // بعد ذلك، ولأن inner مغلقة على نطاق الدالة الخارجية
    // يظل المتغير `prompt` متاحًا لها عند استدعائها أخيرًا
}
sayHelloInFiveSeconds("Adam"); // تظهر رسالة "Hello, Adam!" بعد 5 ثوانٍ

///////////////////////////////////
// 5. المزيد عن الكائنات، والبواني والنماذج الأولية

// يمكن أن تحوي الكائنات دوالّ
var myObj = {
    myFunc: function(){
        return "Hello world!";
    }
};
myObj.myFunc(); // = "Hello world!"

// عند استدعاء الدوال المرتبطة بكائن، يمكنها الوصول إلى الكائن
// الذي ترتبط به باستخدام الكلمة المفتاحية `this`
myObj = {
    myString: "Hello world!",
    myFunc: function(){
        return this.myString;
    }
};
myObj.myFunc(); // = "Hello world!"

// تتحدد قيمة `this` حسب طريقة استدعاء الدالة لا مكان تعريفها
// لذلك لا تعمل الدالة إذا لم تُستدعَ في سياق الكائن
var myFunc = myObj.myFunc;
myFunc(); // = undefined

// وعلى العكس، يمكن إسناد دالة إلى الكائن فتصل إليه عبر `this`
// حتى إن لم تكن مرتبطة به عند تعريفها
var myOtherFunc = function(){
    return this.myString.toUpperCase();
};
myObj.myOtherFunc = myOtherFunc;
myObj.myOtherFunc(); // = "HELLO WORLD!"

// ويمكن أيضًا تحديد السياق الذي تُنفَّذ فيه الدالة عند استدعائها
// باستخدام `call` أو `apply`

var anotherFunc = function(s){
    return this.myString + s;
};
anotherFunc.call(myObj, " And Hello Moon!"); // = "Hello World! And Hello Moon!"

// الدالة `apply` مطابقة تقريبًا، لكنها تأخذ مصفوفة من الوسطاء

anotherFunc.apply(myObj, [" And Hello Sun!"]); // = "Hello World! And Hello Sun!"

// وهذا مفيد مع دالة تقبل سلسلة من الوسطاء
// عندما تريد تمرير مصفوفة إليها

Math.min(42, 6, 27); // = 6
Math.min([42, 6, 27]); // = NaN (نتيجة غير مرغوبة)
Math.min.apply(Math, [42, 6, 27]); // = 6

// لكن أثر `call` و `apply` مؤقت
// وعندما نريده دائمًا نستخدم `bind`

var boundFunc = anotherFunc.bind(myObj);
boundFunc(" And Hello Saturn!"); // = "Hello World! And Hello Saturn!"

// يمكن استخدام `bind` أيضًا لتثبيت بعض وسطاء الدالة (currying)

var product = function(a, b){ return a * b; };
var doubler = product.bind(this, 2);
doubler(8); // = 16

// عند استدعاء دالة بالكلمة `new` يُنشأ كائن جديد
// ويصبح متاحًا للدالة عبر الكلمة `this`
// وتُسمى الدوال المصممة لهذا الاستدعاء بواني (constructors)

var MyConstructor = function(){
    this.myNumber = 5;
};
myNewObj = new MyConstructor(); // = {myNumber: 5}
myNewObj.myNumber; // = 5

// على خلاف معظم اللغات كائنية التوجه الشائعة، لا يوجد في JavaScript
// مفهوم "نسخ" تُنشأ من مخططات "أصناف"، بل تجمع اللغة
// الإنشاء والوراثة في مفهوم واحد هو "النموذج الأولي" (prototype)

// لكل كائن في JavaScript نموذج أولي، وعند محاولة الوصول إلى خاصية
// غير موجودة في الكائن نفسه، يبحث المفسّر عنها في نموذجه الأولي

// تتيح بعض بيئات JavaScript الوصول إلى النموذج الأولي للكائن
// عبر الخاصية السحرية `__proto__`، وهي مفيدة للشرح
// لكنها ليست جزءًا من المعيار، وسنصل إلى الطرق القياسية لاحقًا
var myObj = {
    myString: "Hello world!"
};
var myPrototype = {
    meaningOfLife: 42,
    myFunc: function(){
        return this.myString.toLowerCase();
    }
};

myObj.__proto__ = myPrototype;
myObj.meaningOfLife; // = 42

// وهذا يعمل مع الدوال أيضًا
myObj.myFunc(); // = "hello world!"

// وإذا لم توجد الخاصية في النموذج الأولي
// يستمر البحث في النموذج الأولي لذلك النموذج، وهكذا
myPrototype.__proto__ = {
    myBoolean: true
};
myObj.myBoolean; // = true

// لا يحدث أي نسخ هنا، فكل كائن يخزّن مرجعًا إلى نموذجه الأولي
// أي أن تعديل النموذج الأولي ينعكس في كل مكان
myPrototype.meaningOfLife = 43;
myObj.meaningOfLife; // = 43

// تمر تعليمة for/in على خصائص الكائن
// وتصعد في سلسلة النماذج الأولية حتى تصل إلى null
for (var x in myObj){
    console.log(myObj[x]);
}
/// تطبع:
// Hello world!
// 43
// [Function: myFunc]
// true

// للاقتصار على الخصائص المرتبطة بالكائن نفسه
// دون نماذجه الأولية، استخدم التحقق `hasOwnProperty()`
for (var x in myObj){
    if (myObj.hasOwnProperty(x)){
        console.log(myObj[x]);
    }
}
/// تطبع:
// Hello world!

// ذكرنا أن `__proto__` ليست قياسية، ولا توجد طريقة قياسية
// لتغيير النموذج الأولي لكائن موجود، لكن هناك طريقتان
// لإنشاء كائن جديد بنموذج أولي محدد

// الأولى هي Object.create، وهي إضافة حديثة إلى JavaScript
// لذلك ليست متاحة في كل البيئات بعد
var myObj = Object.create(myPrototype);
myObj.meaningOfLife; // = 43

// الطريقة الثانية تعمل في كل مكان، وتعتمد على البواني
// للبواني خاصية اسمها prototype، وهي *ليست* النموذج الأولي
// للباني نفسه، بل النموذج الأولي الذي تأخذه الكائنات الجديدة
// عند إنشائها بذلك الباني والكلمة new
MyConstructor.prototype = {
    myNumber: 5,
    getMyNumber: function(){
        return this.myNumber;
    }
};
var myNewObj2 = new MyConstructor();
myNewObj2.getMyNumber(); // = 5
myNewObj2.myNumber = 6;
myNewObj2.getMyNumber(); // = 6

// للأنواع المدمجة مثل النصوص والأعداد بوانٍ أيضًا
// تُنشئ كائنات مغلِّفة مكافئة
var myNumber = 12;
var myNumberObj = new Number(12);
myNumber == myNumberObj; // = true

// لكنها ليست مكافئة تمامًا
typeof myNumber; // = 'number'
typeof myNumberObj; // = 'object'
myNumber === myNumberObj; // = false
if (0){
    // لن تُنفَّذ هذه الشيفرة لأن 0 تُعامل على أنها خاطئة
}
if (new Number(0)){
   // ستُنفَّذ هذه الشيفرة لأن الأعداد المغلَّفة كائنات
   // والكائنات تُعامل دائمًا على أنها صحيحة
}

// لكن الكائنات المغلِّفة والأنواع المدمجة تشترك في النموذج الأولي
// لذلك يمكنك مثلًا إضافة وظيفة جديدة إلى النصوص
String.prototype.firstCharacter = function(){
    return this.charAt(0);
};
"abc".firstCharacter(); // = "a"

// يُستخدم ذلك كثيرًا فيما يُسمى "polyfilling"، أي تنفيذ المزايا
// الأحدث في JavaScript باستخدام مجموعة أقدم من اللغة
// لتعمل في البيئات القديمة مثل المتصفحات غير المحدَّثة

// ذكرنا مثلًا أن Object.create ليست متاحة في كل البيئات
// لكن يمكننا استخدامها بهذه الطريقة
if (Object.create === undefined){ // لا تستبدلها إذا كانت موجودة
    Object.create = function(proto){
        // أنشئ بانيًا مؤقتًا بالنموذج الأولي المطلوب
        var Constructor = function(){};
        Constructor.prototype = proto;
        // ثم استخدمه لإنشاء كائن جديد بذلك النموذج الأولي
        return new Constructor();
    };
}

// إضافات ES6

// تتيح الكلمة "let" تعريف متغيرات في نطاق الكتلة
// بدلًا من نطاق الدالة كما تفعل الكلمة var
let name = "Billy";

// يمكن إسناد قيم جديدة إلى المتغيرات المعرّفة باستخدام let
name = "William";

// تتيح الكلمة "const" تعريف متغير في نطاق الكتلة مثل let
// لكن لا يمكن إعادة إسناد قيمته بعد تحديدها

const pi = 3.14;

pi = 4.13; // لا يمكنك فعل ذلك

// في ES6 صيغة جديدة للدوال تُسمى "صيغة لامبدا"
// وتتيح تعريف الدوال في نطاق الكتلة
// كما في المتغيرات المعرّفة باستخدام const و let

const isEven = (number) => {
    return number % 2 === 0;
};

isEven(7); // false

// "المكافئ" لهذه الدالة بالصيغة التقليدية

function isEven(number) {
    return number % 2 === 0;
};

// وضعنا كلمة "المكافئ" بين علامتي اقتباس لأن الدالة المعرّفة
// بصيغة لامبدا لا يمكن استدعاؤها قبل تعريفها
// والمثال التالي استخدام غير صحيح

add(1, 8);

const add = (firstNumber, secondNumber) => {
    return firstNumber + secondNumber;
};
```

## لمزيد من القراءة

توفّر [شبكة مطوري Mozilla (MDN)](https://developer.mozilla.org/en-US/docs/Web/JavaScript)
توثيقًا ممتازًا للغة JavaScript كما تُستخدم في المتصفحات.

ويغطي مقال MDN
[إعادة تقديم JavaScript](https://developer.mozilla.org/en-US/docs/Web/JavaScript/A_re-introduction_to_JavaScript)
كثيرًا من المفاهيم المذكورة هنا بتفصيل أكبر. وقد اقتصر هذا الدليل عن قصد على
لغة JavaScript نفسها، فإذا أردت معرفة المزيد عن استخدامها في صفحات الويب،
فابدأ بالتعرف على
[نموذج كائن المستند (DOM)](https://developer.mozilla.org/en-US/docs/Using_the_W3C_DOM_Level_1_Core).

[JavaScript Garden](https://shamansir.github.io/JavaScript-Garden/) دليل متعمق
لكل الأجزاء المخالفة للحدس في اللغة.

[JavaScript: The Definitive Guide](https://www.amazon.com/gp/product/0596805527/)
دليل ومرجع كلاسيكي.

[Eloquent JavaScript](https://eloquentjavascript.net/) من تأليف Marijn Haverbeke
كتاب ممتاز عن JavaScript، ومعه طرفية مدمجة لتجربة الأمثلة.

[javascript.info](https://javascript.info/) دورة حديثة تشرح أساسيات JavaScript
(اللغة نفسها والتعامل مع المتصفح) وموضوعات متقدمة بشرح موجز.
