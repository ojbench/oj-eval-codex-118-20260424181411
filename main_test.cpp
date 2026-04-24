#include "src.hpp"
#include <iostream>
int main(){
    fraction<int> f; std::cout<<f<<"\n"; // 0/1
    f = fraction<int>(2,-6);
    std::cout<<f<<"\n"; // -1/3
    auto g = f ^ -1ll; // (-1/3)^-1 = -3/1
    std::cout<<g<<"\n";
    fraction<int> a = 1, b = 2;
    std::cout<<(int)(a<b)<<"\n";
    std::cout<<(double)fraction<int>(2,6)<<"\n";
    try{
        fraction<int> z(0); auto k = z ^ -5ll; (void)k;
    }catch(const std::exception &e){ std::cout<<e.what()<<"\n"; }
}
