#include<iostream>
#include<algorithm>
#include<cstring>

class term { //项
 public:
   int a, b, c, d;

   term() {}
   term(int _a, int _b, int _c, int _d) {
      a = _a; b = _b; c = _c; d = _d;
   }
   bool operator == (const term &obj) const { // 相等表示是同类项
      return b == obj.b && c == obj.c && d == obj.d;
   }
   bool operator != (const term &obj) const {
      return b != obj.b || c != obj.c || d != obj.d;
   }
   bool operator < (const term &obj) const {
      if (b != obj.b) {
         return b > obj.b;
      } else if (c != obj.c) {
         return c > obj.c;
      } else {
         return d > obj.d;
      }
   }
};

class poly { //多项式
 public:
   int n;
   term *t;

   poly() {n = 0; t = NULL;}
   poly(int _n) { // 构造函数
      n = _n;
      t = new term[n];
   }
   poly(const poly &p) {
      n = p.n;
      t = new term[n];
      for (int i = 0; i < n; ++i) {
         t[i] = p.t[i];
      }
   }
   void simplify() { // 合并同类项 
      int m = 0;
      std::sort(t, t + n);
      for (int i = 0; i + 1 < n; ++i) {
         if (t[i] == t[i + 1]) {
            t[i + 1].a += t[i].a;
            t[i].a = 0;
         }
      }
      for (int i = 0; i < n; ++i) {
         if (t[i].a) ++m;
      }
      term *p = new term[m];
      for (int i = 0, j = 0; i < n; ++i) {
         if (t[i].a) {
            p[j++] = t[i];
         }
      }
      if (t != NULL) delete []t;
      t = p;
      n = m;
   }
   poly operator + (const poly &obj) const {
      poly ans(n + obj.n);
      for (int i = 0; i < n; ++i) ans.t[i] = t[i];
      for (int i = 0; i < obj.n; ++i) ans.t[i + n] = obj.t[i];
      ans.simplify();
      return ans;
   }
   poly operator - (const poly &obj) const {
      poly ans(n + obj.n);
      for (int i = 0; i < n; ++i) ans.t[i] = t[i];
      for (int i = 0; i < obj.n; ++i) {
         ans.t[i + n] = obj.t[i];
         ans.t[i + n].a *= -1;
      }
      ans.simplify();
      return ans;
   }
   poly operator * (const poly &obj) const {
      poly ans(n * obj.n);
      for (int i = 0, cnt = 0; i < n; ++i) {
         for (int j = 0; j < obj.n; ++j, ++cnt) {
            ans.t[cnt] = term(t[i].a * obj.t[j].a, t[i].b + obj.t[j].b, t[i].c + obj.t[j].c, t[i].d + obj.t[j].d);
         }
      }
      ans.simplify();
      return ans;
   }
   poly& operator = (const poly &obj) {
      if (&obj == this) return *this;
      n = obj.n;
      if (t != NULL) delete []t;
      t = new term[n];
      for (int i = 0; i < n; ++i) {
         t[i] = obj.t[i];
      }
      return *this;
   }
   poly derivate() const {
      poly ans = poly(n * 3);
      int m = 0;
      for (int i = 0; i < n; ++i) {
         int a = t[i].a, b = t[i].b, c = t[i].c, d = t[i].d;
         if (b) ans.t[m++] = term(a * b, b - 1, c, d);
         if (c) ans.t[m++] = term(a * c, b, c - 1, d + 1);
         if (d) ans.t[m++] = term(-a * d, b, c + 1, d - 1);
      }
      ans.n = m;
      ans.simplify();
      return ans;
   }
   bool is_zero() const {
      poly tmp = *this;
      tmp.simplify();
      return tmp.n == 0;
   }
   bool is_one() const {
      poly tmp = *this;
      tmp.simplify();
      term e(1, 0, 0, 0);
      return n == 1 && tmp.t[0] == e && tmp.t[0].a == 1;
   }
   void output(int type) {
      simplify();
      if (type && n > 1) putchar('(');
      for (int i = 0; i < n; ++i) {
         if (t[i].a > 0) {
            if (i) putchar('+');
         } else if (t[i].a < 0) {
            putchar('-');
         }
         if (abs(t[i].a) > 1 || t[i].b + t[i].c + t[i].d == 0) {
            std::cout << abs(t[i].a);
         }
         if (t[i].b) {
            std::cout << "x";
            if (t[i].b > 1) std::cout << "^" << t[i].b;
         }
         if (t[i].c) {
            std::cout << "sin";
            if (t[i].c > 1) std::cout << "^" << t[i].c;
            std::cout << "x";
         }
         if (t[i].d) {
            std::cout << "cos";
            if (t[i].d > 1) std::cout << "^" << t[i].d;
            std::cout << "x";
         }
      }
      if (type && n > 1) putchar(')');
   }
   ~poly() { // 析构函数，释放内存
      if (t != NULL) delete []t;
   }
};

class frac { //分式
 public:
   poly p, q;

   frac() {}
   frac(int x) {
      p = poly(1);
		p.t[0] = term(x, 0, 0, 0);
      q = poly(1);
		q.t[0] = term(1, 0, 0, 0);
   }
   frac(term _p) {
      q = poly(1);
      q.t[0] = term(1, 0, 0, 0);
      p = poly(1);
		p.t[0] = _p;
   }
   frac(poly _p, poly _q) : p(_p), q(_q) {}

   frac operator + (const frac &obj) const {
      return frac(p * obj.q + q * obj.p, q * obj.q); // p1/q1+p2/q2=(p1*q2+p2*q1)/(q1*q2)
   }
   frac operator - (const frac &obj) const {
      return frac(p * obj.q - q * obj.p, q * obj.q); // p1/q1-p2/q2=(p1*q2-p2*q1)/(q1*q2)
   }
   frac operator * (const frac &obj) const {
      return frac(p * obj.p, q * obj.q);
   }
   frac operator / (const frac &obj) const {
      return frac(p * obj.q, q * obj.p);
   }
   frac derivate() const {
      poly p_ = p.derivate(), q_ = q.derivate();
      return frac(p_ * q - q_ * p, q * q);
   }
   void simplify() {
      p.simplify(); q.simplify();
   }
   void output() {
      simplify();
      if (p.is_zero()) puts("0");
      else if (q.is_one()) {
         p.output(0);
         puts("");
      } else {
         p.output(1);
         putchar('/');
         q.output(1);
         puts("");
      }
   }
};

int get_number(char *s, int l, int r) {
   int ans = 0, f = 1;
   if (s[l] == '-') f = -1, ++l;
   if (s[l] < '0' || s[l] > '9') return f;
   for (int i = l; i < r; ++i) {
      if (s[i] < '0' || s[i] > '9') break;
      ans = (ans << 3) + (ans << 1) + s[i] - '0';
   }
   return ans * f;
}

term get_term(char *s, int l, int r) {
   int a = get_number(s, l, r), b = 0, c = 0, d = 0;
   for (int i = l, flag = 0; i < r; ++i) {
      if (s[i] == 'x' && !flag) {
         b = 1;
         if (s[i + 1] == '^') b = get_number(s, i + 2, r);
      } else if (s[i] == 'n') {
         c = 1;
         flag = 1;
         if (s[i + 1] == '^') c = get_number(s, i + 2, r);
      } else if (s[i] == 'c') {
         d = 1;
         flag = 1;
         if (s[i + 3] == '^') d = get_number(s, i + 4, r);
      }
   }
   return term(a, b, c, d);
}

frac dfs(char *s, int l, int r) {  // 递归求解，将表达式转化为分式
   int f = 1, w = 0;
   for (int i = l; i + 1 < r; ++i) {
      if (s[i] == '(') ++w;
      if (s[i] == ')') --w;
      if (w == 0) f = 0;
   }
   if (s[l] == '(' && s[r - 1] == ')' && f == 1) {
      return dfs(s, l + 1, r - 1);
   } else {
      for (int i = r - 1, c = 0; i > l; --i) {
         if (s[i] == '(') ++c;
         else if (s[i] == ')') --c;
         else if (s[i] == '+' && !c) {
            return dfs(s, l, i) + dfs(s, i + 1, r);
         } else if (s[i] == '-' && !c) {
            return dfs(s, l, i) - dfs(s, i + 1, r);
         }
      }
      for (int i = r - 1, c = 0; i > l; --i) {
         if (s[i] == '(') ++c;
         else if (s[i] == ')') --c;
         else if (s[i] == '*' && !c) {
            return dfs(s, l, i) * dfs(s, i + 1, r);
         } else if (s[i] == '/' && !c) {
            return dfs(s, l, i) / dfs(s, i + 1, r);
         }
      }
      return frac(get_term(s, l, r));
   }
}

void solve(char *s, int n) {
   frac tmp = dfs(s, 0, n);
   tmp.output();
   tmp.derivate().output();
}

int main() {
   std::string str;
   std::cin >> str;
   int n = str.length();
   char *s = new char[n + 2];
   for (int i = 0; i < n; ++i) s[i] = str[i];
   solve(s, n);
   delete []s;
   return 0;
}

/*
1+x+x^2+x^3+sinx+cosx+sinxcosx+sin^2xcos^2x+xsinxcosx
1/(x+1/(sinx+cosx)+cosx)
(sinx+x^2)/2x^2

(sinx+sin^2x+cos^2x+x^3+sinxcosx+sin^2xcos^2x)/(1+sinx/(cosx-x^2-xsin^4xcos^2x))

*/