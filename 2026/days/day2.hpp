#pragma once

#include <vector>
#include <array>

namespace Day2{
    struct Waypoint{
        char c;
        unsigned int value;
    };
    
    int part1();
    int part2();
    std::vector<Waypoint> getData();
    std::array<int, 6> getDataFreq();
}