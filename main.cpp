#include <algorithm>
#include <cctype>
#include <cmath>
#include <functional>
#include <iomanip>
#include <iostream>
#include <limits>
#include <sstream>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <vector>

namespace {

constexpr double kPi = 3.14159265358979323846;
constexpr double kE = 2.71828182845904523536;

struct CalcState {
    bool degreeMode = false;  // false = RAD, true = DEG
    double memory = 0.0;
    double ans = 0.0;
};

std::string ToLower(std::string s) {
    std::transform(s.begin(), s.end(), s.begin(), [](unsigned char c) {
        return static_cast<char>(std::tolower(c));
    });
    return s;
}

std::string Trim(const std::string& s) {
    const auto left = s.find_first_not_of(" \t\r\n");
    if (left == std::string::npos) return "";
    const auto right = s.find_last_not_of(" \t\r\n");
    return s.substr(left, right - left + 1);
}

double Factorial(double x) {
    if (!std::isfinite(x)) {
        throw std::runtime_error("factorial 的輸入必須是有限數值");
    }
    if (x < 0.0) {
        throw std::runtime_error("factorial 不支援負數");
    }
    const double rx = std::round(x);
    if (std::abs(x - rx) > 1e-12) {
        throw std::runtime_error("factorial 只支援整數");
    }
    if (rx > 170.0) {
        throw std::runtime_error("factorial 超出 double 可表示範圍");
    }
    unsigned int n = static_cast<unsigned int>(rx);
    double result = 1.0;
    for (unsigned int i = 2; i <= n; ++i) {
        result *= static_cast<double>(i);
    }
    return result;
}

double ToRadians(double angle, bool degreeMode) {
    return degreeMode ? angle * (kPi / 180.0) : angle;
}

double FromRadians(double angle, bool degreeMode) {
    return degreeMode ? angle * (180.0 / kPi) : angle;
}

long long GcdLL(long long a, long long b) {
    if (a < 0) a = -a;
    if (b < 0) b = -b;
    while (b != 0) {
        long long t = a % b;
        a = b;
        b = t;
    }
    return a;
}

long long LcmLL(long long a, long long b) {
    if (a == 0 || b == 0) return 0;
    long long g = GcdLL(a, b);
    __int128 v = static_cast<__int128>(a / g) * static_cast<__int128>(b);
    if (v < 0) v = -v;
    if (v > static_cast<__int128>(std::numeric_limits<long long>::max())) {
        throw std::runtime_error("lcm 結果超出整數範圍");
    }
    return static_cast<long long>(v);
}

class Parser {
public:
    Parser(std::string input, CalcState* state) : input_(std::move(input)), state_(state) {}

    double Parse() {
        pos_ = 0;
        double value = ParseExpression();
        SkipSpaces();
        if (!IsEnd()) {
            throw std::runtime_error("無法解析的字元: '" + std::string(1, input_[pos_]) + "'");
        }
        return value;
    }

private:
    double ParseExpression() { return ParseAddSub(); }

    double ParseAddSub() {
        double left = ParseMulDiv();
        while (true) {
            SkipSpaces();
            if (Match('+')) {
                left += ParseMulDiv();
            } else if (Match('-')) {
                left -= ParseMulDiv();
            } else {
                break;
            }
        }
        return left;
    }

    double ParseMulDiv() {
        double left = ParsePower();
        while (true) {
            SkipSpaces();
            if (Match('*')) {
                left *= ParsePower();
            } else if (Match('/')) {
                double rhs = ParsePower();
                if (rhs == 0.0) throw std::runtime_error("除以 0");
                left /= rhs;
            } else if (Match('%')) {
                double rhs = ParsePower();
                if (rhs == 0.0) throw std::runtime_error("模除 0");
                left = std::fmod(left, rhs);
            } else {
                break;
            }
        }
        return left;
    }

    double ParsePower() {
        double base = ParseUnary();
        SkipSpaces();
        if (Match('^')) {
            double exp = ParsePower();  // right-associative
            base = std::pow(base, exp);
        }
        return base;
    }

    double ParseUnary() {
        SkipSpaces();
        if (Match('+')) return ParseUnary();
        if (Match('-')) return -ParseUnary();
        return ParsePostfix();
    }

    double ParsePostfix() {
        double value = ParsePrimary();
        while (true) {
            SkipSpaces();
            if (Match('!')) {
                value = Factorial(value);
            } else {
                break;
            }
        }
        return value;
    }

    double ParsePrimary() {
        SkipSpaces();
        if (Match('(')) {
            double v = ParseExpression();
            SkipSpaces();
            if (!Match(')')) throw std::runtime_error("缺少 ')'");
            return v;
        }

        if (IsAlpha(Peek())) {
            std::string name = ParseIdentifier();
            SkipSpaces();
            if (Match('(')) {
                std::vector<double> args;
                SkipSpaces();
                if (!Match(')')) {
                    while (true) {
                        args.push_back(ParseExpression());
                        SkipSpaces();
                        if (Match(')')) break;
                        if (!Match(',')) throw std::runtime_error("函數參數缺少 ',' 或 ')'");
                    }
                }
                return EvalFunction(name, args);
            }
            return EvalIdentifier(name);
        }

        return ParseNumber();
    }

    double ParseNumber() {
        SkipSpaces();
        std::size_t start = pos_;
        bool sawDigit = false;

        while (std::isdigit(static_cast<unsigned char>(Peek()))) {
            ++pos_;
            sawDigit = true;
        }
        if (Peek() == '.') {
            ++pos_;
            while (std::isdigit(static_cast<unsigned char>(Peek()))) {
                ++pos_;
                sawDigit = true;
            }
        }
        if (!sawDigit) {
            throw std::runtime_error("預期數字");
        }
        if (Peek() == 'e' || Peek() == 'E') {
            ++pos_;
            if (Peek() == '+' || Peek() == '-') ++pos_;
            bool expDigit = false;
            while (std::isdigit(static_cast<unsigned char>(Peek()))) {
                ++pos_;
                expDigit = true;
            }
            if (!expDigit) throw std::runtime_error("科學記號格式錯誤");
        }

        const std::string token = input_.substr(start, pos_ - start);
        try {
            return std::stod(token);
        } catch (...) {
            throw std::runtime_error("數字格式錯誤: " + token);
        }
    }

    double EvalIdentifier(const std::string& rawName) const {
        std::string name = ToLower(rawName);
        if (name == "pi") return kPi;
        if (name == "e") return kE;
        if (name == "ans") return state_->ans;
        if (name == "m") return state_->memory;
        throw std::runtime_error("未知識別字: " + rawName);
    }

    static long long CheckIntArg(double v, const std::string& fn) {
        if (!std::isfinite(v)) throw std::runtime_error(fn + " 需要有限整數參數");
        double rv = std::round(v);
        if (std::abs(rv - v) > 1e-12) throw std::runtime_error(fn + " 只支援整數參數");
        if (rv > static_cast<double>(std::numeric_limits<long long>::max()) ||
            rv < static_cast<double>(std::numeric_limits<long long>::min())) {
            throw std::runtime_error(fn + " 參數超出整數範圍");
        }
        return static_cast<long long>(rv);
    }

    double EvalFunction(const std::string& rawName, const std::vector<double>& args) const {
        const std::string name = ToLower(rawName);

        auto expectArgs = [&](std::size_t n) {
            if (args.size() != n) {
                std::ostringstream oss;
                oss << name << " 需要 " << n << " 個參數";
                throw std::runtime_error(oss.str());
            }
        };

        if (name == "sin") {
            expectArgs(1);
            return std::sin(ToRadians(args[0], state_->degreeMode));
        }
        if (name == "cos") {
            expectArgs(1);
            return std::cos(ToRadians(args[0], state_->degreeMode));
        }
        if (name == "tan") {
            expectArgs(1);
            return std::tan(ToRadians(args[0], state_->degreeMode));
        }
        if (name == "asin") {
            expectArgs(1);
            return FromRadians(std::asin(args[0]), state_->degreeMode);
        }
        if (name == "acos") {
            expectArgs(1);
            return FromRadians(std::acos(args[0]), state_->degreeMode);
        }
        if (name == "atan") {
            expectArgs(1);
            return FromRadians(std::atan(args[0]), state_->degreeMode);
        }
        if (name == "atan2") {
            expectArgs(2);
            return FromRadians(std::atan2(args[0], args[1]), state_->degreeMode);
        }
        if (name == "sinh") {
            expectArgs(1);
            return std::sinh(args[0]);
        }
        if (name == "cosh") {
            expectArgs(1);
            return std::cosh(args[0]);
        }
        if (name == "tanh") {
            expectArgs(1);
            return std::tanh(args[0]);
        }
        if (name == "sqrt") {
            expectArgs(1);
            if (args[0] < 0.0) throw std::runtime_error("sqrt 參數不得小於 0");
            return std::sqrt(args[0]);
        }
        if (name == "cbrt") {
            expectArgs(1);
            return std::cbrt(args[0]);
        }
        if (name == "log") {
            expectArgs(1);
            if (args[0] <= 0.0) throw std::runtime_error("log 參數必須大於 0");
            return std::log10(args[0]);
        }
        if (name == "ln") {
            expectArgs(1);
            if (args[0] <= 0.0) throw std::runtime_error("ln 參數必須大於 0");
            return std::log(args[0]);
        }
        if (name == "exp") {
            expectArgs(1);
            return std::exp(args[0]);
        }
        if (name == "abs") {
            expectArgs(1);
            return std::abs(args[0]);
        }
        if (name == "floor") {
            expectArgs(1);
            return std::floor(args[0]);
        }
        if (name == "ceil") {
            expectArgs(1);
            return std::ceil(args[0]);
        }
        if (name == "round") {
            expectArgs(1);
            return std::round(args[0]);
        }
        if (name == "pow") {
            expectArgs(2);
            return std::pow(args[0], args[1]);
        }
        if (name == "max") {
            if (args.size() < 2) throw std::runtime_error("max 需要至少 2 個參數");
            return *std::max_element(args.begin(), args.end());
        }
        if (name == "min") {
            if (args.size() < 2) throw std::runtime_error("min 需要至少 2 個參數");
            return *std::min_element(args.begin(), args.end());
        }
        if (name == "gcd") {
            expectArgs(2);
            long long a = CheckIntArg(args[0], "gcd");
            long long b = CheckIntArg(args[1], "gcd");
            return static_cast<double>(GcdLL(a, b));
        }
        if (name == "lcm") {
            expectArgs(2);
            long long a = CheckIntArg(args[0], "lcm");
            long long b = CheckIntArg(args[1], "lcm");
            return static_cast<double>(LcmLL(a, b));
        }

        throw std::runtime_error("未知函數: " + rawName);
    }

    std::string ParseIdentifier() {
        std::size_t start = pos_;
        while (IsAlphaNum(Peek()) || Peek() == '_') ++pos_;
        return input_.substr(start, pos_ - start);
    }

    void SkipSpaces() {
        while (!IsEnd() && std::isspace(static_cast<unsigned char>(input_[pos_]))) ++pos_;
    }

    char Peek() const {
        if (IsEnd()) return '\0';
        return input_[pos_];
    }

    bool Match(char c) {
        if (Peek() == c) {
            ++pos_;
            return true;
        }
        return false;
    }

    bool IsEnd() const { return pos_ >= input_.size(); }

    static bool IsAlpha(char c) { return std::isalpha(static_cast<unsigned char>(c)) != 0; }
    static bool IsAlphaNum(char c) { return std::isalnum(static_cast<unsigned char>(c)) != 0; }

    std::string input_;
    std::size_t pos_ = 0;
    CalcState* state_;
};

void PrintHelp() {
    std::cout
        << "=== C++ 工程計算機 (CLI) ===\n"
        << "輸入數學式即可計算，支援:\n"
        << "1) 運算子: + - * / % ^ ( ) 以及階乘 !\n"
        << "2) 常數: pi, e, ans, m\n"
        << "3) 函數: sin cos tan asin acos atan atan2 sinh cosh tanh\n"
        << "        sqrt cbrt log ln exp abs floor ceil round\n"
        << "        pow max min gcd lcm\n"
        << "4) 科學記號: 1.23e-4\n"
        << "5) 角度模式: mode deg 或 mode rad\n"
        << "6) 記憶體: mc, mr, m+, m-, ms <expr>\n"
        << "其他指令: help, exit\n";
}

}  // namespace

int main() {
    CalcState state;

    PrintHelp();
    std::cout << std::fixed << std::setprecision(12);

    std::string line;
    while (true) {
        std::cout << (state.degreeMode ? "[DEG] " : "[RAD] ") << ">> ";
        if (!std::getline(std::cin, line)) break;

        line = Trim(line);
        if (line.empty()) continue;

        const std::string lower = ToLower(line);
        if (lower == "exit" || lower == "quit") break;
        if (lower == "help") {
            PrintHelp();
            continue;
        }
        if (lower == "mode deg") {
            state.degreeMode = true;
            std::cout << "已切換到 DEG 模式\n";
            continue;
        }
        if (lower == "mode rad") {
            state.degreeMode = false;
            std::cout << "已切換到 RAD 模式\n";
            continue;
        }
        if (lower == "mc") {
            state.memory = 0.0;
            std::cout << "M = 0\n";
            continue;
        }
        if (lower == "mr") {
            std::cout << "M = " << state.memory << '\n';
            continue;
        }
        if (lower == "m+") {
            state.memory += state.ans;
            std::cout << "M = " << state.memory << '\n';
            continue;
        }
        if (lower == "m-") {
            state.memory -= state.ans;
            std::cout << "M = " << state.memory << '\n';
            continue;
        }
        if (lower.rfind("ms ", 0) == 0) {
            std::string expr = Trim(line.substr(3));
            try {
                Parser parser(expr, &state);
                state.memory = parser.Parse();
                std::cout << "M = " << state.memory << '\n';
            } catch (const std::exception& ex) {
                std::cout << "錯誤: " << ex.what() << '\n';
            }
            continue;
        }

        try {
            Parser parser(line, &state);
            const double value = parser.Parse();
            state.ans = value;
            std::cout << value << '\n';
        } catch (const std::exception& ex) {
            std::cout << "錯誤: " << ex.what() << '\n';
        }
    }

    std::cout << "Bye.\n";
    return 0;
}
