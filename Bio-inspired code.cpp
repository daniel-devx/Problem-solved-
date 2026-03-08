#include <bits/stdc++.h>
using namespace std;

const int POP_SIZE = 50;
const int GENERATIONS = 100;
const double PC = 0.80;
const double PM = 0.25;

const int BITS = 10;
const int CHROM_LEN = 40;

random_device rd;
mt19937 gen(rd());
uniform_real_distribution<> rand01(0.0,1.0);

struct Individual{
    vector<int> gene;
    double fitness;
};

double decode(vector<int>& g,int start,double min,double max){
    int val=0;
    for(int i=0;i<BITS;i++)
        val = val*2 + g[start+i];

    double maxInt = pow(2,BITS)-1;
    return min + (max-min)*val/maxInt;
}

double fitnessFunc(double x1,double x2,double x3,double x4){
    return 2*x1*x2*x3*x4
           -4*x1*x2*x3
           -2*x2*x3*x4
           -x1*x2
           -x3*x4
           +pow(x1,2)+pow(x2,2)+pow(x3,2)+pow(x4,2)
           -2*x1-4*x2+4*x3-2*x4;
}

Individual randomInd(){
    Individual ind;
    ind.gene.resize(CHROM_LEN);
    for(int i=0;i<CHROM_LEN;i++)
        ind.gene[i]=rand01(gen)>0.5;
    return ind;
}

void evaluate(Individual &ind){
    double x1=decode(ind.gene,0,1,3);
    double x2=decode(ind.gene,10,0,5);
    double x3=decode(ind.gene,20,-2,1);
    double x4=decode(ind.gene,30,0,4);

    ind.fitness = fitnessFunc(x1,x2,x3,x4);
}

Individual roulette(vector<Individual>& pop){
    double sum=0;
    for(auto&p:pop) sum+=p.fitness;

    double pick = rand01(gen)*sum;
    double cur=0;

    for(auto&p:pop){
        cur+=p.fitness;
        if(cur>=pick) return p;
    }
    return pop.back();
}

void crossover(Individual &a,Individual &b){
    if(rand01(gen) < PC){
        int point = rand()%CHROM_LEN;
        for(int i=point;i<CHROM_LEN;i++)
            swap(a.gene[i],b.gene[i]);
    }
}

void mutate(Individual &ind){
    for(int i=0;i<CHROM_LEN;i++)
        if(rand01(gen)<PM)
            ind.gene[i]=!ind.gene[i];
}

int main(){

    vector<Individual> pop(POP_SIZE);
    for(auto &p:pop){
        p=randomInd();
        evaluate(p);
    }

    ofstream file("ga_results.csv");
    file<<"Generation,Best,Average\n";

    for(int g=0; g<GENERATIONS; g++){

        double best=-1e9, avg=0;
        for(auto&p:pop){
            best=max(best,p.fitness);
            avg+=p.fitness;
        }
        avg/=POP_SIZE;

        file<<g<<","<<best<<","<<avg<<"\n";

        vector<Individual> newPop;

        while(newPop.size()<POP_SIZE){
            Individual p1=roulette(pop);
            Individual p2=roulette(pop);

            crossover(p1,p2);
            mutate(p1);
            mutate(p2);

            evaluate(p1);
            evaluate(p2);

            newPop.push_back(p1);
            if(newPop.size()<POP_SIZE)
                newPop.push_back(p2);
        }
        pop=newPop;
    }

    file.close();
    cout<<"Done. Results saved to ga_results.csv\n";
}
