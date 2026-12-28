package app

class Greeter(private val name: String) {
    fun greet(): String {
        return "Hello, " + name
    }
}
