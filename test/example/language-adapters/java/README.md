# Noclip in Java

Java 21 or later, with nothing but its own library.

```sh
javac -d build $(find src -name '*.java')
java -cp build backrooms.cli.Noclip --seed 7
java -cp build backrooms.cli.Escape --seed 7 --moves ssdddwdsssdwddwwwaaaaas
```

`test` needs JUnit 5 on the class path.

| File | Shows |
| --- | --- |
| `src/backrooms/package-info.java` | A file that holds only a package and its Javadoc |
| `src/backrooms/Rng.java` | An interface of the library implemented, a generic method, and a wildcard |
| `src/backrooms/maze/Side.java` | An enum whose constants have bodies, and fields declared together |
| `src/backrooms/maze/Grid.java` | A sealed class, a record inside it, and two locals declared by one type |
| `src/backrooms/maze/Maze.java` | A type and members it inherits, a label that shares a local's name, lambdas, and a method reference |
| `src/backrooms/level/Drawing.java` | A functional interface with constants and a default method |
| `src/backrooms/level/Theme.java` | A record with a table of its own kind and a compact constructor |
| `src/backrooms/level/Level.java` | A builder nested in the class it builds, static imports, one of them of every side, and a type argument given to a method |
| `src/backrooms/entities/Smiler.java` | A class only of static methods |
| `src/backrooms/game/Move.java` | A `switch` that gives a value, and quotes written as characters |
| `src/backrooms/game/Ending.java` | A sealed interface, and a `switch` over the records it permits |
| `src/backrooms/game/Escape.java` | An inner class that reaches the fields around it, by `Escape.this` too, and a type written with its package |
| `src/backrooms/notes/Found.java`, `src/backrooms/notes/FieldNotes.java` | An annotation read as the program runs, text blocks full of code, a record inside a method, and an anonymous class |
| `src/backrooms/cli/Options.java` | A record with a comma in a component's type, a `static` block, and patterns with `when` |
| `src/backrooms/cli/Noclip.java`, `src/backrooms/cli/Escape.java` | `var` given what a method returns, and two classes of one name, `Escape` |
| `test/` | A nested test class, and a test given its values by an annotation |
