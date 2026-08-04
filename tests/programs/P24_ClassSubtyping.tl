// P24: Class Subtyping and Safe Downcast Tests

// Class hierarchy (self-contained — no dependency on P20)
class Animal(name:String, age:Int) = {
    function speak(self:Animal) : String = "...";
};
class Dog(breed:String) extends Animal = {
    function speak(self:Dog) : String = "Woof!";
};
class Cat() extends Animal = {
    function speak(self:Cat) : String = "Meow!";
};
class Puppy(toy:String) extends Dog = {
    function speak(self:Puppy) : String = "Yap!";
};

// T1: Pass subclass to function expecting superclass (value-level polymorphism)
function animalName(a:Animal) : String = a.name;
function t1() : String = animalName(Dog.new("Rex", 5, "Lab"));

// T2: Nested subtyping — grandchild passed where grandparent expected
function t2() : String = animalName(Puppy.new("Tiny", 1, "Poodle", "bone"));

// T3: Pattern match on subclass constructors (function-level match)
function classifyAnimal(a:Animal) : String = match
    | Dog(n, age, breed) -> breed
    | Cat(n, age) -> "cat"
    | _ -> "other";
function t3() : String = classifyAnimal(Dog.new("Rex", 5, "Lab"));

// T4: Pattern match Cat branch
function t4() : String = classifyAnimal(Cat.new("Whiskers", 2));

// T5: Pattern match wildcard (base Animal)
function t5() : String = classifyAnimal(Animal.new("Generic", 3));

// T6-T9: Safe downcast — helper for matching Maybe(Dog)
function matchDogBreed(m:Maybe(Dog)) : String = match
    | Just(d) -> d.breed
    | Nothing -> "not a dog";

function rexAsAnimal() : Animal = Dog.new("Rex", 5, "Lab");
function catAsAnimal() : Animal = Cat.new("Whiskers", 2);
function puppyAsAnimal() : Animal = Puppy.new("Max", 1, "Poodle", "ball");

// T6: Safe downcast succeeds — dynamic Dog → Just(Dog)
function t6() : String = matchDogBreed(downcast(Dog, rexAsAnimal()));

// T7: Safe downcast fails — dynamic Cat → Nothing
function t7() : String = matchDogBreed(downcast(Dog, catAsAnimal()));

// T8: Dynamic Puppy downcasts to Dog because Puppy <: Dog
function t8() : String = matchDogBreed(downcast(Dog, puppyAsAnimal()));

// T9: Dynamic base Animal does not downcast to Dog
function t9() : String = matchDogBreed(downcast(Dog, Animal.new("Generic", 3)));

function downcastScore() : Int =
    (if t6() == "Lab" then 1 else 0) +
    (if t7() == "not a dog" then 1 else 0) +
    (if t8() == "Poodle" then 1 else 0) +
    (if t9() == "not a dog" then 1 else 0);
