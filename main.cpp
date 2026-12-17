#include <iostream>
#include <sstream>
#include <string>
#include <utility>

using namespace std;

template <typename T>
struct MyVector {
    T* data = nullptr;
    size_t sz = 0, cap = 0;

    MyVector() = default;
    MyVector(size_t n, const T& val = T()) : sz(n), cap(n ? n : 1), data(new T[cap]) {
        for (size_t i = 0; i < sz; ++i) data[i] = val;
    }
    MyVector(const MyVector& o) : sz(o.sz), cap(o.cap), data(cap ? new T[cap] : nullptr) {
        for (size_t i = 0; i < sz; ++i) data[i] = o.data[i];
    }
    MyVector& operator=(const MyVector& o) {
        if (this != &o) {
            delete[] data;
            sz = o.sz; cap = o.cap;
            data = cap ? new T[cap] : nullptr;
            for (size_t i = 0; i < sz; ++i) data[i] = o.data[i];
        }
        return *this;
    }
    ~MyVector() { delete[] data; }

    void push_back(const T& val) {
        if (sz == cap) {
            cap = cap ? cap * 2 : 4;
            T* nd = new T[cap];
            for (size_t i = 0; i < sz; ++i) nd[i] = data[i];
            delete[] data;
            data = nd;
        }
        data[sz++] = val;
    }
    size_t size() const { return sz; }
    bool empty() const { return sz == 0; }
    T& operator[](size_t i) { return data[i]; }
    const T& operator[](size_t i) const { return data[i]; }
};

struct Edge { int u, v, w; };

template <typename T, typename Cmp>
void mergeRuns(MyVector<T>& a, int l, int m, int r, Cmp cmp) {
    int n1 = m - l + 1, n2 = r - m;
    MyVector<T> L(n1), R(n2);
    for (int i = 0; i < n1; ++i) L[i] = a[l + i];
    for (int j = 0; j < n2; ++j) R[j] = a[m + 1 + j];
    int i = 0, j = 0, k = l;
    while (i < n1 && j < n2) a[k++] = !cmp(R[j], L[i]) ? L[i++] : R[j++];
    while (i < n1) a[k++] = L[i++];
    while (j < n2) a[k++] = R[j++];
}

template <typename T, typename Cmp>
void timSort(MyVector<T>& a, Cmp cmp) {
    int n = (int)a.size(), minRun = n, r = 0;
    while (minRun >= 64) { r |= (minRun & 1); minRun >>= 1; }
    minRun += r;

    for (int i = 0; i < n; i += minRun) {
        int end = (i + minRun - 1 < n - 1) ? i + minRun - 1 : n - 1;
        for (int j = i + 1; j <= end; ++j) {
            T tmp = a[j]; int k = j - 1;
            while (k >= i && cmp(tmp, a[k])) { a[k + 1] = a[k]; --k; }
            a[k + 1] = tmp;
        }
    }
    for (int sz = minRun; sz < n; sz *= 2)
        for (int l = 0; l < n; l += 2 * sz) {
            int m = l + sz - 1, end = (l + 2 * sz - 1 < n - 1) ? l + 2 * sz - 1 : n - 1;
            if (m < end) mergeRuns(a, l, m, end, cmp);
        }
}

struct DSU {
    MyVector<int> p, r;
    DSU(int n) : p(n), r(n, 0) { for (int i = 0; i < n; ++i) p[i] = i; }
    int find(int x) { return p[x] == x ? x : p[x] = find(p[x]); }
    bool unite(int a, int b) {
        a = find(a); b = find(b);
        if (a == b) return false;
        if (r[a] < r[b]) swap(a, b);
        p[b] = a;
        if (r[a] == r[b]) r[a]++;
        return true;
    }
};

struct Graph {
    int V = 0;
    MyVector<string> names;
    MyVector<MyVector<int>> adjMat, incMat;
    MyVector<MyVector<pair<int, int>>> adjList;
    MyVector<Edge> edges;

    bool read() {
        string line, tok;
        if (!getline(cin, line)) return false;
        stringstream ss(line);
        while (ss >> tok) names.push_back(tok);
        V = (int)names.size();
        if (V < 1 || V > 50) return false;

        for (int i = 0; i < V; ++i)
            for (int j = i + 1; j < V; ++j)
                if (names[i] == names[j]) return false;

        adjMat = MyVector<MyVector<int>>(V, MyVector<int>(V, 0));
        adjList = MyVector<MyVector<pair<int, int>>>(V);

        for (int i = 0; i < V; ++i) {
            if (!getline(cin, line)) return false;
            stringstream rs(line);
            int cnt = 0;
            while (rs >> tok) {
                if (cnt >= V) return false;
                for (char c : tok) if (c < '0' || c > '9') return false;
                int w = stoi(tok);
                if (w > 1023) return false;
                adjMat[i][cnt] = w;
                if (i < cnt && w > 0) {
                    edges.push_back({i, cnt, w});
                    adjList[i].push_back({cnt, w});
                    adjList[cnt].push_back({i, w});
                }
                cnt++;
            }
            if (cnt != V) return false;
        }

        int E = (int)edges.size();
        incMat = MyVector<MyVector<int>>(V, MyVector<int>(E, 0));
        for (int e = 0; e < E; ++e)
            incMat[edges[e].u][e] = incMat[edges[e].v][e] = edges[e].w;
        return true;
    }

    int dfs(int v, MyVector<bool>& vis) {
        vis[v] = true;
        int c = 1;
        for (size_t i = 0; i < adjList[v].size(); ++i)
            if (!vis[adjList[v][i].first]) c += dfs(adjList[v][i].first, vis);
        return c;
    }

    int bfs(int s) {
        MyVector<bool> vis(V, false);
        MyVector<int> q(V);
        int h = 0, t = 0, c = 0;
        vis[s] = true; q[t++] = s;
        while (h < t) {
            int u = q[h++]; c++;
            for (size_t i = 0; i < adjList[u].size(); ++i) {
                int to = adjList[u][i].first;
                if (!vis[to]) { vis[to] = true; q[t++] = to; }
            }
        }
        return c;
    }

    bool solve() {
        MyVector<bool> vis(V, false);
        if (dfs(0, vis) != V || bfs(0) != V) return false;

        timSort(edges, [](const Edge& a, const Edge& b) { return a.w < b.w; });

        DSU dsu(V);
        MyVector<pair<string, string>> mst;
        int total = 0;

        for (size_t i = 0; i < edges.size(); ++i) {
            if (dsu.unite(edges[i].u, edges[i].v)) {
                string u = names[edges[i].u], v = names[edges[i].v];
                if (u > v) swap(u, v);
                mst.push_back({u, v});
                total += edges[i].w;
            }
        }
        if ((int)mst.size() != V - 1) return false;

        timSort(mst, [](const pair<string, string>& a, const pair<string, string>& b) {
            return a < b;
        });

        for (int i = 0; i < V; ++i) cout << (i ? " " : "") << names[i];
        cout << "\n";
        for (int i = 0; i < V; ++i) {
            for (int j = 0; j < V; ++j) cout << (j ? " " : "") << adjMat[i][j];
            cout << "\n";
        }
        cout << "\n";

        for (size_t i = 0; i < mst.size(); ++i)
            cout << mst[i].first << " " << mst[i].second << "\n";
        cout << total << "\n";
        return true;
    }
};

int main() {
    Graph g;
    if (!g.read() || !g.solve()) {
        cerr << "Error\n";
        return 1;
    }
    return 0;
}
