#include "numerics/ode.h"
#include "test_support.h"

#include <array>
#include <cmath>
#include <concepts>
#include <limits>

namespace {

struct State {
    double u, v, time;
    bool operator==(const State&) const = default;
};

// M = {{2, 0}, {1, 3}}. The exact equations are u' = -u^3, v' = -rate*v.
// Solve the two triangular rows directly.
struct Decay {
    using increment_type = std::array<double, 2>;
    using Stage = ode::LinearStage<double, State, increment_type>;

    struct Workspace {
        Workspace() = default;
        Workspace(const Workspace&) = delete;
        double a{}, d{};
        std::array<increment_type, 2> forces{};
        State current{}, mass_state{};
        std::size_t setups = 0, solves = 0, fail_at = 2;
    };
    using workspace_type = Workspace;

    double rate = 1;

    bool solve_stage(const Stage& s,
                     workspace_type& w,
                     increment_type& k) const {
        CHECK(s.increments.size() == s.index);
        CHECK(s.mass_weights.size() == s.index);
        CHECK(s.rhs_weights.size() == s.index + 1);
        if (s.index == 0) {
            CHECK(s.current == s.initial);
            ++w.setups;
            w.a = 1 + 3 * s.gamma * s.h * s.initial.u * s.initial.u;
            w.d = 1 + s.gamma * s.h * rate;
        }
        ++w.solves;
        w.current = s.current;
        w.mass_state = s.mass_state;
        const double u = s.current.u;
        const double f = -u * u * u;
        w.forces[s.index] = {2 * f, f - 3 * rate * s.current.v};
        increment_type rhs{};
        for (std::size_t j = 0; j <= s.index; ++j)
            for (std::size_t row = 0; row < 2; ++row)
                rhs[row] += s.h * s.rhs_weights[j] * w.forces[j][row];
        for (std::size_t j = 0; j < s.index; ++j) {
            const auto& p = s.increments[j];
            rhs[0] += s.mass_weights[j] * 2 * p[0];
            rhs[1] += s.mass_weights[j] * (p[0] + 3 * p[1]);
        }
        k[0] = rhs[0] / (2 * w.a);
        k[1] = (rhs[1] - w.a * k[0]) / (3 * w.d);
        return s.index != w.fail_at;
    }

    template <std::size_t N>
    State advance(State x,
                  const std::array<increment_type, N>& increments,
                  const std::array<double, N>& weights,
                  std::size_t count,
                  double h,
                  double c) const {
        for (std::size_t i = 0; i < count; ++i) {
            x.u += weights[i] * increments[i][0];
            x.v += weights[i] * increments[i][1];
        }
        x.time += c * h;
        return x;
    }
};

template <typename Tableau>
void check_method(Tableau tableau) {
    const ode::Integrator solver(tableau);
    static_assert(decltype(solver)::IMPLICIT && decltype(solver)::ORDER == 2);
    const State initial{1, 1, 0};
    const auto error = [&](std::size_t n) {
        Decay::Workspace w;
        State x = initial;
        for (std::size_t i = 0; i < n; ++i)
            CHECK(solver.step(x, 1.0 / n, Decay{}, x, w));
        CHECK(w.setups == n && w.solves == n * Tableau::STAGES);
        CHECK(x.time == 1);
        return std::abs(x.u - 1 / std::sqrt(3.0));
    };
    const double ratio = error(32) / error(64);
    CHECK(ratio > 3.8 && ratio < 4.2);

    Decay::Workspace w;
    State out{7, 8, 9};
    for (double invalid : {std::numeric_limits<double>::infinity(),
                           std::numeric_limits<double>::quiet_NaN()}) {
        CHECK(!solver.step(initial, invalid, Decay{}, out, w));
        CHECK(out == State{7, 8, 9});
    }
    CHECK(solver.step(initial, 0, Decay{}, out, w));
    CHECK(out == initial && w.solves == 0);
    for (std::size_t i = 0; i < Tableau::STAGES; ++i) {
        w.fail_at = i;
        CHECK(!solver.step(out, 0.1, Decay{}, out, w));
        CHECK(out == initial);
    }

    // Retry in the same workspace, backwards. Check stage time, mass
    // evaluation point and the independent linear stability function.
    w.fail_at = Tableau::STAGES;
    constexpr double H = -0.125;
    CHECK(solver.step(initial, H, Decay{}, out, w));
    CHECK(out.time == H);
    const double gamma = Tableau::STAGES == 1 ? 0.5 : 1 - std::sqrt(0.5);
    const double denominator = 1 + H * gamma;
    if constexpr (Tableau::STAGES == 1) {
        CHECK(std::abs(out.v - (1 - H / 2) / denominator) < 1e-14);
    } else {
        constexpr bool ROS = std::same_as<Tableau, ode::ROS2Tableau<double>>;
        const double c = ROS ? 1 : 2 * gamma;
        CHECK(w.current.time == c * H);
        CHECK(std::abs(w.current.v - (1 - c * H / denominator)) < 1e-14);
        CHECK(w.mass_state == (ROS ? initial : w.current));
        const double exact =
            (1 - (1 - 2 * gamma) * H) / (denominator * denominator);
        CHECK(std::abs(out.v - exact) < 1e-14);
        CHECK(solver.step(initial, 1, Decay{1e6}, out, w));
        CHECK(std::abs(out.v) < 1e-5);
    }
}

}  // namespace

int main() {
    return test::run("ode_linear_test", [] {
        check_method(ode::CrankNicolsonTableau<double>{});
        check_method(ode::ROS2Tableau<double>{});
        check_method(ode::TRBDF2Tableau<double>{});
    });
}
