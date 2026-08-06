/// Phase 2 source acceptance: equality, coercions, and nominal subtyping.

function p42_assert_int(name:String, actual:Int, expected:Int) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p42_assert_str(name:String, actual:String, expected:String) : Eff { console:Console } Unit = action {
    if actual == expected
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function p42_proof_score(p:PropEq(a, x, x)) : Int = match p
    | Refl -> 1;

function p42_alpha_apply(f:(left:Nat) -> Nat, input:Nat) : Nat = f(input);

function p42_nat_score(n:Nat) : Int = match
    | Z -> 0
    | Succ(previous) -> 1 + p42_nat_score(previous);

class P42Animal(name:String) = {
    function speak(self:P42Animal) : String = "animal"
};

class P42Dog(breed:String) extends P42Animal = {
    override function speak(self:P42Dog) : String = "dog"
};

class P42Cat() extends P42Animal = {
    override function speak(self:P42Cat) : String = "cat"
};

function p42_as_animal(dog:P42Dog) : P42Animal = dog;

function p42_cat_as_animal(cat:P42Cat) : P42Animal = cat;

function p42_speak(animal:P42Animal) : String = animal.speak();

function p42_dog_breed(result:Maybe(P42Dog)) : String = match
    | Nothing -> "none"
    | Just(dog) -> dog.breed;

function p42_animal_refl(animal:P42Animal) : PropEq(P42Animal, animal, animal) = Refl;

function run_all() : Eff { console:Console } Unit = action {
    putStrLn("=== Phase 2 Equality and Subtyping ===");
    p42_assert_int("propositional reflexivity", p42_proof_score(Refl), 1);
    p42_assert_int("alpha-equivalent Pi binders", p42_nat_score(p42_alpha_apply(fn(other) = Succ(other), Z)), 1);
    p42_assert_str("explicit nominal upcast", p42_as_animal(P42Dog.new("Ada", "Collie")).name, "Ada");
    p42_assert_str("upcast dynamic dispatch", p42_speak(P42Dog.new("Ada", "Collie")), "dog");
    p42_assert_str("dependent result after upcast", p42_speak(P42Dog.new("Max", "Lab")), "dog");
    p42_assert_int("dependent class reflexivity", p42_proof_score(p42_animal_refl(P42Dog.new("Ada", "Collie"))), 1);
    p42_assert_str("checked downcast success", p42_dog_breed(downcast(P42Dog, p42_as_animal(P42Dog.new("Ada", "Collie")))), "Collie");
    p42_assert_str("checked downcast failure", p42_dog_breed(downcast(P42Dog, p42_cat_as_animal(P42Cat.new("Mina")))), "none");
    putStrLn("=== Done ===");
};
