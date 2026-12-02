#include "day1.hpp"

#include <cstdio>
#include <string>
#include <fstream>
#include <map>

using namespace Day1;

int Day1::part1(){
    std::map<int, int> datas = getData();
    int common[3] = { -1, -1, -1};
    int commonFreq[3] = {-1, -1, -1};
    for (const auto& [key, value] : datas){
        printf("%d, %d\n", key, value);
        for (int i = 0; i < 3; ++i){
            if (common[i] == -1){
                common[i] = key;
                commonFreq[i] = value;
                break;
            }
            else if (commonFreq[i] < value){
                common[i] = key;
                commonFreq[i] = value;
                break;
            }
        }
        // Bubble Sort
        for (int i = 0; i < 2; ++i){
            bool swapped = false;
            for (int j = 0; j < 2 - i; ++j){
                if (commonFreq[j] > commonFreq[j+1]){
                    int id = common[j];
                    int freq = commonFreq[j];
                    common[j] = common[j+1];
                    commonFreq[j] = commonFreq[j+1];
                    common[j+1] = id;
                    commonFreq[j+1] = freq;
                    swapped = true;
                }
            }
            if (!swapped) break;
        }
    }
    printf("%d, %d, %d, %d, %d, %d\n", common[0], common[1], common[2], commonFreq[0], commonFreq[1], commonFreq[2]);
    return common[0] * common[1] * common[2];
}

int Day1::part2(){
    std::map<int, int> datas = getData();
    int common[3] = { -1, -1, -1};
    int commonFreq[3] = {-1, -1, -1};
    for (const auto& [key, value] : datas){
        printf("%d, %d\n", key, value);
        for (int i = 0; i < 3; ++i){
            if (common[i] == -1){
                common[i] = key;
                commonFreq[i] = value;
                break;
            }
            else if (commonFreq[i] > value){
                common[i] = key;
                commonFreq[i] = value;
                break;
            }
        }
        // Bubble Sort
        for (int i = 0; i < 2; ++i){
            bool swapped = false;
            for (int j = 0; j < 2 - i; ++j){
                if (commonFreq[j] > commonFreq[j+1]){
                    int id = common[j];
                    int freq = commonFreq[j];
                    common[j] = common[j+1];
                    commonFreq[j] = commonFreq[j+1];
                    common[j+1] = id;
                    commonFreq[j+1] = freq;
                    swapped = true;
                }
            }
            if (!swapped) break;
        }
    }
    printf("%d, %d, %d, %d, %d, %d\n", common[0], common[1], common[2], commonFreq[0], commonFreq[1], commonFreq[2]);
    return common[0] * common[1] * common[2];
}

std::map<int, int> Day1::getData(){
    std::string line;
    std::map<int, int> datas;
    std::ifstream file("./data/day1.txt");
    while(std::getline(file, line)){
        int num = std::stoi(&line[0]);
        if (datas.find(num) != datas.end())
            datas[num]++;
        else datas[num] = 1;
    }
    file.close();
    return datas;
}