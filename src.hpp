// Only allowed headers per problem statement
#include <iostream>
#include <stdexcept>

// Exception class as specified
struct divided_by_zero final : std::exception {
public:
    divided_by_zero()   = default;
    ~divided_by_zero()  = default;
    const char *what() const noexcept override { return "Divided by zero!"; }
};

// Utility: absolute value for signed-like _Tp
template <typename _Tp>
inline _Tp _abs_tp(const _Tp &x) { return x < 0 ? -x : x; }

// Utility: swap without relying on additional headers
template <typename _Tp>
inline void _swap_tp(_Tp &a, _Tp &b) { _Tp t = a; a = b; b = t; }

// gcd for (non-negative) integers of type _Tp
template <typename _Tp>
inline _Tp _gcd_tp(_Tp x, _Tp y) {
    // ensure non-negative
    if (x < 0) x = -x;
    if (y < 0) y = -y;
    while (y != _Tp()) { // while (y != 0)
        _Tp r = x % y;
        x = y;
        y = r;
    }
    return x;
}

// fast power for _Tp (non-negative exponent)
template <typename _Tp>
inline _Tp _fast_pow_tp(_Tp base, unsigned long long exp) {
    _Tp res = _Tp(1);
    while (exp) {
        if (exp & 1ull) res *= base;
        base *= base;
        exp >>= 1ull;
    }
    return res;
}

template <typename _Tp>
struct fraction {
public:
    // Constructors
    fraction();             // default 0/1
    fraction(_Tp x);        // x/1
    fraction(_Tp x, _Tp y); // x/y

    // Arithmetic operators
    fraction operator + (const fraction &)  const;
    fraction operator - (const fraction &)  const;
    fraction operator * (const fraction &)  const;
    fraction operator / (const fraction &)  const;
    fraction operator ^ (long long)         const;

    fraction &operator += (const fraction &);
    fraction &operator -= (const fraction &);
    fraction &operator *= (const fraction &);
    fraction &operator /= (const fraction &);
    fraction &operator ^= (long long);

    explicit operator double()  const;  // to double
    explicit operator bool()    const;  // to bool

    // Comparisons
    template <typename U>
    friend bool operator == (const fraction<U> &, const fraction<U> &);
    template <typename U>
    friend bool operator <  (const fraction<U> &, const fraction<U> &);

    // Output
    template <typename U>
    friend std::ostream & operator << (std::ostream &, const fraction<U> &);

private:
    _Tp num_;
    _Tp den_;

    // Normalize to simplest form, denominator > 0, 0 -> 0/1
    void normalize_() {
        if (den_ < _Tp()) { // move sign to numerator
            den_ = -den_;
            num_ = -num_;
        }
        if (num_ == _Tp()) { // zero
            den_ = _Tp(1);
            return;
        }
        _Tp g = _gcd_tp(num_, den_);
        if (g != _Tp(1)) {
            num_ /= g;
            den_ /= g;
        }
    }
};

// Implementations
template <typename _Tp>
fraction<_Tp>::fraction() : num_(_Tp()), den_(_Tp(1)) {}

template <typename _Tp>
fraction<_Tp>::fraction(_Tp x) : num_(x), den_(_Tp(1)) { normalize_(); }

template <typename _Tp>
fraction<_Tp>::fraction(_Tp x, _Tp y) : num_(x), den_(y) {
    if (den_ == _Tp()) throw divided_by_zero();
    normalize_();
}

template <typename _Tp>
fraction<_Tp> fraction<_Tp>::operator+(const fraction &rhs) const {
    // (a/b) + (c/d) = (ad + cb) / bd
    const _Tp &a = num_; const _Tp &b = den_;
    const _Tp &c = rhs.num_; const _Tp &d = rhs.den_;
    // Reduce intermediate overflow: compute with lcm via gcd(b,d)
    _Tp g = _gcd_tp(b, d);
    fraction res;
    res.num_ = a * (d / g) + c * (b / g);
    res.den_ = (b / g) * d;
    res.normalize_();
    return res;
}

template <typename _Tp>
fraction<_Tp> fraction<_Tp>::operator-(const fraction &rhs) const {
    const _Tp &a = num_; const _Tp &b = den_;
    const _Tp &c = rhs.num_; const _Tp &d = rhs.den_;
    _Tp g = _gcd_tp(b, d);
    fraction res;
    res.num_ = a * (d / g) - c * (b / g);
    res.den_ = (b / g) * d;
    res.normalize_();
    return res;
}

template <typename _Tp>
fraction<_Tp> fraction<_Tp>::operator*(const fraction &rhs) const {
    // Cross-cancel to avoid overflow: (a/g1 * c/g2) / (b/g2 * d/g1)
    _Tp a = num_, b = den_;
    _Tp c = rhs.num_, d = rhs.den_;
    _Tp g1 = _gcd_tp(_abs_tp(a), d);
    if (g1 != _Tp(1)) { a /= g1; d /= g1; }
    _Tp g2 = _gcd_tp(_abs_tp(c), b);
    if (g2 != _Tp(1)) { c /= g2; b /= g2; }
    fraction res;
    res.num_ = a * c;
    res.den_ = b * d;
    res.normalize_();
    return res;
}

template <typename _Tp>
fraction<_Tp> fraction<_Tp>::operator/(const fraction &rhs) const {
    if (rhs.num_ == _Tp()) throw divided_by_zero();
    // (a/b) / (c/d) = (a*d)/(b*c) with cross-cancel
    _Tp a = num_, b = den_;
    _Tp c = rhs.num_, d = rhs.den_;
    // invert rhs: c/d -> d/c
    // Cross-cancel: a with c, d with b
    _Tp g1 = _gcd_tp(_abs_tp(a), _abs_tp(c));
    if (g1 != _Tp(1)) { a /= g1; c /= g1; }
    _Tp g2 = _gcd_tp(d, b);
    if (g2 != _Tp(1)) { d /= g2; b /= g2; }
    fraction res;
    res.num_ = a * d;
    res.den_ = b * c;
    if (res.den_ == _Tp()) throw divided_by_zero();
    res.normalize_();
    return res;
}

template <typename _Tp>
fraction<_Tp> fraction<_Tp>::operator^(long long k) const {
    if (k == 0) return fraction(_Tp(1), _Tp(1));
    if (num_ == _Tp()) {
        if (k < 0) throw divided_by_zero();
        return fraction(_Tp(), _Tp(1)); // 0/1 for k>0
    }
    bool neg_exp = k < 0;
    unsigned long long p;
    if (!neg_exp) {
        p = static_cast<unsigned long long>(k);
    } else {
        // Convert -k to unsigned without relying on LLONG_MIN
        long long kp1 = k + 1; // safe step towards zero
        p = static_cast<unsigned long long>(-kp1) + 1ull; // equals -k
    }
    fraction res;
    if (!neg_exp) {
        res.num_ = _fast_pow_tp(_abs_tp(num_), p);
        res.den_ = _fast_pow_tp(den_, p);
        if (num_ < _Tp() && (p & 1ull)) res.num_ = -res.num_;
    } else {
        // negative exponent: invert
        res.num_ = _fast_pow_tp(den_, p);
        res.den_ = _fast_pow_tp(_abs_tp(num_), p);
        if (num_ < _Tp() && (p & 1ull)) res.den_ = -res.den_;
        if (res.den_ == _Tp()) throw divided_by_zero();
    }
    res.normalize_();
    return res;
}

template <typename _Tp>
fraction<_Tp> &fraction<_Tp>::operator+=(const fraction &rhs) { return *this = *this + rhs; }

template <typename _Tp>
fraction<_Tp> &fraction<_Tp>::operator-=(const fraction &rhs) { return *this = *this - rhs; }

template <typename _Tp>
fraction<_Tp> &fraction<_Tp>::operator*=(const fraction &rhs) { return *this = *this * rhs; }

template <typename _Tp>
fraction<_Tp> &fraction<_Tp>::operator/=(const fraction &rhs) { return *this = *this / rhs; }

template <typename _Tp>
fraction<_Tp> &fraction<_Tp>::operator^=(long long k) { return *this = *this ^ k; }

template <typename _Tp>
fraction<_Tp>::operator double() const {
    // rely on explicit conversion from _Tp to double
    return static_cast<double>(num_) / static_cast<double>(den_);
}

template <typename _Tp>
fraction<_Tp>::operator bool() const { return num_ != _Tp(); }

template <typename _Tp>
bool operator==(const fraction<_Tp> &lhs, const fraction<_Tp> &rhs) {
    // fractions are normalized, direct compare is fine
    return lhs.num_ == rhs.num_ && lhs.den_ == rhs.den_;
}

template <typename _Tp>
bool operator<(const fraction<_Tp> &lhs, const fraction<_Tp> &rhs) {
    // compare a/b < c/d  <=>  a*d < c*b
    return lhs.num_ * rhs.den_ < rhs.num_ * lhs.den_;
}

template <typename _Tp>
std::ostream &operator<<(std::ostream &os, const fraction<_Tp> &f) {
    os << f.num_ << '/' << f.den_;
    return os;
}
