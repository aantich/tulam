/// Cross-backend class construction, inheritance, and dispatch tests.

function class_assert_int(name:String, actual:Int, expected:Int)
    : Eff { console:Console } Unit =
    action {
        if actual == expected
        then putStrLn(concat(concat("  PASS: ", name), concat(" = ", show(actual))))
        else putStrLn(concat(concat(concat(concat("  FAIL: ", name), " expected "), show(expected)), concat(" got ", show(actual))));
    };

function class_assert_str(name:String, actual:String, expected:String)
    : Eff { console:Console } Unit =
    action {
        if actual == expected
        then putStrLn(concat(concat("  PASS: ", name), concat(" = ", actual)))
        else putStrLn(concat(concat(concat(concat("  FAIL: ", name), " expected "), expected), concat(" got ", actual)));
    };

class TestAnimal(name:String, age:Int) = {
    function speak(self:TestAnimal) : String = "...";
    function info(self:TestAnimal) : String = self.name
};

class TestDog(breed:String) extends TestAnimal = {
    override function speak(self:TestDog) : String = "Woof!";
    function fetch(self:TestDog, item:String) : String = item
};

class TestPuppy(toy:String) extends TestDog = {
    override function speak(self:TestPuppy) : String = "Yip!"
};

class TestCat() extends TestAnimal = {
    override function speak(self:TestCat) : String = "Meow!"
};

class TestLoudDog() extends TestDog = {
    override function speak(self:TestLoudDog) : String = super.speak()
};

function speak_as_animal(animal:TestAnimal) : String = animal.speak();

function dog_as_animal() : TestAnimal = TestDog.new("Buddy", 3, "Lab");
function cat_as_animal() : TestAnimal = TestCat.new("Misty", 2);
function puppy_as_animal() : TestAnimal = TestPuppy.new("Max", 1, "Poodle", "ball");

function downcast_breed(m:Maybe(TestDog)) : String = match
    | Just(dog) -> dog.breed
    | Nothing -> "not a dog";

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Class Backend Tests ===");
    class_assert_str("base field", TestAnimal.new("Rex", 5).name, "Rex");
    class_assert_int("base int field", TestAnimal.new("Rex", 5).age, 5);
    class_assert_str("base method", TestAnimal.new("Rex", 5).speak(), "...");
    class_assert_str("override", TestDog.new("Buddy", 3, "Lab").speak(), "Woof!");
    class_assert_str("inherited method", TestDog.new("Buddy", 3, "Lab").info(), "Buddy");
    class_assert_str("deep override", TestPuppy.new("Max", 1, "Poodle", "ball").speak(), "Yip!");
    class_assert_str("method argument", TestDog.new("Buddy", 3, "Lab").fetch("stick"), "stick");
    class_assert_str("base-typed dynamic dispatch", speak_as_animal(TestDog.new("Buddy", 3, "Lab")), "Woof!");
    class_assert_str("lexical super dispatch", TestLoudDog.new("Buddy", 3, "Lab").speak(), "Woof!");
    class_assert_str("downcast exact class", downcast_breed(downcast(TestDog, dog_as_animal())), "Lab");
    class_assert_str("downcast unrelated runtime class", downcast_breed(downcast(TestDog, cat_as_animal())), "not a dog");
    class_assert_str("downcast accepts target descendant", downcast_breed(downcast(TestDog, puppy_as_animal())), "Poodle");
    class_assert_str("downcast rejects base runtime class", downcast_breed(downcast(TestDog, TestAnimal.new("Generic", 4))), "not a dog");
    putStrLn("=== Done ===");
};
