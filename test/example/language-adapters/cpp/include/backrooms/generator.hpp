// A coroutine that yields values one at a time, the way the escape hands
// out one line for every turn.
#pragma once

#include <coroutine>
#include <cstddef>
#include <exception>
#include <iterator>
#include <optional>
#include <type_traits>
#include <utility>

namespace backrooms {

template <typename Value>
class Generator {
public:
    struct promise_type;
    using Handle = std::coroutine_handle<promise_type>;

    struct promise_type {
        std::optional<Value> current;
        std::exception_ptr failure;

        Generator get_return_object() { return Generator{Handle::from_promise(*this)}; }
        std::suspend_always initial_suspend() noexcept { return {}; }
        std::suspend_always final_suspend() noexcept { return {}; }
        std::suspend_always yield_value(Value value) noexcept(std::is_nothrow_move_assignable_v<Value>)
        {
            current = std::move(value);
            return {};
        }
        void return_void() noexcept {}
        void unhandled_exception() noexcept { failure = std::current_exception(); }
    };

    class Iterator {
    public:
        using value_type = Value;
        using difference_type = std::ptrdiff_t;

        Iterator() = default;
        explicit Iterator(Handle handle) noexcept : handle_{handle} {}

        const Value& operator*() const { return *handle_.promise().current; }
        Iterator& operator++()
        {
            advance(handle_);
            return *this;
        }
        void operator++(int) { ++*this; }
        bool operator==(std::default_sentinel_t) const noexcept { return !handle_ || handle_.done(); }

    private:
        Handle handle_;
    };

    Generator(const Generator&) = delete;
    Generator& operator=(const Generator&) = delete;
    Generator(Generator&& other) noexcept : handle_{std::exchange(other.handle_, {})} {}
    Generator& operator=(Generator&& other) noexcept
    {
        std::swap(handle_, other.handle_);
        return *this;
    }
    ~Generator()
    {
        if (handle_)
            handle_.destroy();
    }

    Iterator begin()
    {
        advance(handle_);
        return Iterator{handle_};
    }
    std::default_sentinel_t end() const noexcept { return {}; }

private:
    explicit Generator(Handle handle) noexcept : handle_{handle} {}

    static void advance(Handle handle)
    {
        handle.resume();
        if (auto failure = std::exchange(handle.promise().failure, nullptr))
            std::rethrow_exception(failure);
    }

    Handle handle_;
};

static_assert(std::input_iterator<Generator<int>::Iterator>);

}  // namespace backrooms
