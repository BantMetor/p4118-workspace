#include <bits/stdc++.h>
using namespace std;
using I = long long;
using Wide = __int128_t;

struct Summary {
    I sum=0, pre=0, suf=0, best=0;
};
Summary join(Summary a, Summary b) {
    return {a.sum+b.sum, max(a.pre,a.sum+b.pre), max(b.suf,b.sum+a.suf),
            max({a.best,b.best,a.suf+b.pre})};
}
struct Line {
    int k;
    I b;
    I at(I x) const {return b+k*x;}
    Line operator+(Line v) const {return {k+v.k,b+v.b};}
};
using Hull = vector<Line>;
// Compare the two successive (or independent) breakpoints exactly.
bool earlier(Line a, Line b, Line c, Line d) {
    return Wide(a.b-b.b)*(d.k-c.k) < Wide(c.b-d.b)*(b.k-a.k);
}
void add(Hull& h, Line p) {
    if (!h.empty() && h.back().k==p.k) {
        if (h.back().b>=p.b) return;
        h.pop_back();
    }
    while (h.size()>1 && !earlier(h[h.size()-2],h.back(),h.back(),p))
        h.pop_back();
    h.push_back(p);
}
Hull envelope(const Hull& a,const Hull& b) {
    Hull h;
    size_t i=0,j=0;
    while(i<a.size() || j<b.size())
        add(h,j==b.size() || (i<a.size() && a[i].k<b[j].k) ? a[i++] : b[j++]);
    return h;
}
Hull plusHull(const Hull& a,const Hull& b) {
    Hull h;
    size_t i=0,j=0;
    for (;;) {
        add(h,a[i]+b[j]);
        if(i+1==a.size() && j+1==b.size()) return h;
        if(j+1==b.size() || (i+1<a.size() && earlier(a[i],a[i+1],b[j],b[j+1]))) ++i;
        else ++j;
    }
}
struct Node {
    Line sum{};
    Hull pre,suf,best;
    I lazy=0;
    void shift(I x) {
        if (!x) return;
        lazy+=x;
        sum.b=sum.at(x);
        for(auto h:{&pre,&suf,&best}) for(auto& l:*h) l.b=l.at(x);
    }
    void pull(const Node& a,const Node& b) {
        sum=a.sum+b.sum;
        pre=envelope(a.pre,plusHull(Hull{a.sum},b.pre));
        suf=envelope(b.suf,plusHull(Hull{b.sum},a.suf));
        best=envelope(envelope(a.best,b.best),plusHull(a.suf,b.pre));
    }
};
struct Op {int type,l,r; I x=0;};
Op readOp(istream& in) {
    Op o{};
    in>>o.type>>o.l>>o.r;
    --o.l;
    if(o.type==1) in>>o.x;
    return o;
}
struct Request {I x; int id;};
struct Block {
    vector<Node> t;
    vector<I> a;
    vector<Request> q;
    I offset=0;
    unsigned bits;
    Block(const I* start,int len,unsigned b):t(4*len),a(start,start+len),bits(b) {
        change(1,0,len,0,len,0,true);
    }
    void change(int u,int l,int r,int L,int R,I x,bool build=false) {
        Node& v=t[u];
        if(!build && L<=l && r<=R) {v.shift(x); return;}
        if(r-l==1) {
            v.sum={1,a[l]};
            v.pre=v.suf=v.best={{0,0},v.sum};
            return;
        }
        int mid=(l+r)/2;
        t[u*2].shift(v.lazy);
        t[u*2+1].shift(v.lazy);
        v.lazy=0;
        if(L<mid) change(u*2,l,mid,L,R,x,build);
        if(R>mid) change(u*2+1,mid,r,L,R,x,build);
        v.pull(t[2*u],t[2*u+1]);
    }
    void flush(vector<Summary>& out) {
        if(q.empty()) return;
        vector<Request> tmp(q.size());
        vector<int> count(1u<<bits);
        // The difference between two valid element values fits in 33 signed bits.
        for(unsigned s=0;s<33;s+=bits) {
            fill(count.begin(),count.end(),0);
            auto digit=[&](Request p){return ((p.x+(1LL<<32))>>s)&(count.size()-1);};
            for(auto p:q) ++count[digit(p)];
            int k=0;
            for(int& c:count) {int d=c;c=k;k+=d;}
            for(auto p:q) tmp[count[digit(p)]++]=p;
            tmp.swap(q);
        }
        size_t i=0,j=0,k=0;
        auto& v=t[1];
        for(auto [x,id]:q) {
            auto eval=[&](const Hull& h,size_t& z){
                while(z+1<h.size() && h[z+1].at(x)>=h[z].at(x)) ++z;
                return h[z].at(x);
            };
            Summary y{v.sum.at(x),eval(v.pre,i),eval(v.suf,j),eval(v.best,k)};
            out[id]=join(out[id],y);
        }
        q.clear();
    }
    void run(int base,const vector<Op>& ops,vector<Summary>& out) {
        int n=int(a.size());
        for(int id=0;id<int(ops.size());++id) {
            auto o=ops[id];
            int l=max(0,o.l-base),r=min(n,o.r-base);
            if(l>=r) continue;
            if(l==0 && r==n) {
                if(o.type==1) offset+=o.x;
                else q.push_back({offset,id});
            } else if(o.type==1) {
                flush(out);
                // Rebase at every partial update to keep offsets bounded.
                for(I& z:a) z+=offset;
                t[1].shift(offset);
                offset=0;
                for(int i=l;i<r;++i) a[i]+=o.x;
                change(1,0,n,l,r,o.x);
            } else {
                auto y=out[id];
                for(int i=l;i<r;++i) {
                    I z=a[i]+offset,p=max(0LL,z);
                    y=join(y,{z,p,p,p});
                }
                out[id]=y;
            }
        }
        flush(out);
    }
};

int main(int argc,char** argv) try {
    if(argc!=2) {cerr<<"usage: solve input.txt\n"; return 1;}
    ifstream batch,initial,history;
    for(auto f:{&batch,&initial,&history}) {
        f->exceptions(ios::badbit|ios::failbit);
        f->open(argv[1],ios::binary);
    }
    int n,m;
    batch>>n>>m;
    auto arrayStart=batch.tellg();
    I dummy;
    for(int i=0;i<n;++i) batch>>dummy;
    auto opStart=batch.tellg();
    int N=max(n,m),B=int(ceil(sqrt(N))),S=int(ceil(pow(N,0.75)));
    unsigned bits=1;
    while((1u<<bits)<unsigned(B)) ++bits;
    for(int time=0;time<m;time+=S) {
        vector<Op> ops(min(S,m-time));
        for(auto& o:ops) o=readOp(batch);
        vector<Summary> out(ops.size());
        initial.seekg(arrayStart);
        for(int left=0;left<n;left+=S) {
            int len=min(S,n-left);
            vector<I> diff(len+1);
            history.seekg(opStart);
            for(int j=0;j<time;++j) {
                auto o=readOp(history);
                int l=max(0,o.l-left),r=min(len,o.r-left);
                if(o.type==1 && l<r) {diff[l]+=o.x;diff[r]-=o.x;}
            }
            I delta=0;
            for(int j=0;j<len;++j) {
                delta+=diff[j];
                initial>>diff[j];
                diff[j]+=delta;
            }
            for(int j=0;j<len;j+=B)
                Block(diff.data()+j,min(B,len-j),bits).run(left+j,ops,out);
        }
        for(size_t i=0;i<ops.size();++i)
            if(ops[i].type==2) cout<<out[i].best<<'\n';
    }
} catch(const ios_base::failure&) {
    cerr<<"Cannot read input file\n";
    return 1;
}
