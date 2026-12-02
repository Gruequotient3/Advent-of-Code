#include "day2.hpp"

#include <string>
#include <fstream>


using namespace Day2;

int Day2::part1(){
    std::vector<Waypoint> datas = getData();
    unsigned int dist = 0;
    for (int i = 1; i < datas.size(); ++i){
        int tmp = (datas[i].value - datas[i-1].value);
        if (!tmp) tmp = 6;
        else if (tmp < 0) tmp += 6;
        dist += tmp;
    }
    return dist;
}

int Day2::part2(){
    std::array<int, 6> datas = getDataFreq();
    unsigned int dist = 0;
    int i = 0;
    int lastValue = 0; 
    do{
        if (i < 0) i += 6;
        int tmp = 6;
        if (i != lastValue) {
            tmp = (i - lastValue) * (datas[i] ? 1 : 0);
            if (tmp < 0) tmp += 6;
            tmp += 6 * (datas[i] > 0 ? datas[i] - 1 : 0);
        }
        else tmp *= datas[i];

        dist += tmp;
        lastValue = datas[i] == 0 ? lastValue : i;
        i--;
    } while(i != 0);
    
    return dist;
}

std::vector<Waypoint> Day2::getData(){
    std::string line;
    std::vector<Waypoint> datas;
    std::ifstream file("./data/day2.txt");
    std::getline(file, line);   

    datas.push_back({'r', 0});
    for (int i = 0; i < line.size(); ++i){
        Waypoint waypoint;
        waypoint.c = line[i];
        switch (line[i]){
            case 'r':
                waypoint.value = 0;
                break;
            case 'o':
                waypoint.value = 1;
                break;
            case 'y':
                waypoint.value = 2;
                break;
            case 'g':
                waypoint.value = 3;
                break;
            case 'b':
                waypoint.value = 4;
                break;
            case 'v':
                waypoint.value = 5;
                break;
        }
        datas.push_back(waypoint);
    }
    file.close();
    return datas;
}


std::array<int, 6> Day2::getDataFreq(){
    std::string line;
    std::array<int, 6> datas = { 0 };
    
    std::ifstream file("./data/day2.txt");
    std::getline(file, line);   
    for (int i = 0; i < line.size(); ++i){
        switch (line[i]){
            case 'r':
                datas[0]++;
                break;
            case 'o':
                datas[1]++;
                break;
            case 'y':
                datas[2]++;
                break;
            case 'g':
                datas[3]++;
                break;
            case 'b':
                datas[4]++;
                break;
            case 'v':
                datas[5]++;
                break;
        }
    }
    file.close();
    return datas;
}
