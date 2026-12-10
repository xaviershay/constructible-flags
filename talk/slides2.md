---
marp: true
theme: uncover
---

# MORE Adventures in Vexilology


---

![Example](img/syc.png)

---

![Example](img/syc.gif)

---

## Approach

* Generate points
* Render primitives using those points

---

## Render

* Fill triangle
* Fill circle
* Mask
* SVG Overlay

---

### Types

* `Point :: (x :: Real, y :: Real)`
* `Line :: (p1 :: Point, p2 :: Point)`
* `Circle :: (centre :: Point, edge :: Point)`

### Operations

* `IntersectLL :: Line -> Line -> Point`
* `IntersectLC :: Line -> Circle -> (Point, Point)`
* `IntersectCC :: Circle -> Circle -> (Point, Point)`

---

### Which flags can we construct?

```
  Cost |  LL |  LC |  CC | ISO | Name
  -----+-----+-----+-----+-----+------------------------------
    18 |   4 |  10 |   4 | SYC | Seychelles
    19 |   3 |   9 |   7 | FRA | France
    24 |   5 |  13 |   6 | JPN | Japan
    40 |   7 |  25 |   8 | GRL | Greenland
    46 |   8 |  28 |  10 | BGD | Bangladesh
    49 |  13 |  24 |  12 | TTO | Trinidad and Tobago
    61 |   9 |  35 |  17 | BWA | Botswana
    85 |  25 |  35 |  25 | DZA | Algeria
    94 |  32 |  43 |  19 | ALA | Åland Islands
   101 |  21 |  56 |  24 | ATG | Antigua and Barbuda
   155 |  61 |  62 |  32 | GBR | United Kingdom
   167 |  37 |  92 |  38 | MHL | Marshall Islands
   187 |  35 | 112 |  40 | MKD | North Macedonia
   200 |  55 |  79 |  66 | NPL | Nepal
```

---

## Which flags _can't_ we construct?  ... and why not?
---

![Example](img/aus.gif)

---

![Example](img/string.jpg)

---

## Line/Line Intersection

$$
\begin{aligned}
y_1 &= ax_1 + b \\
y_2 &= cx_2 + d
\end{aligned}
$$

OBSERVE: Any combination of addition, subtraction, multiplication and division of rational numbers will result in another rational number. We call this a _field_, i.e. "the rationals form a field."

---

## Line/Circle Intersection

(trust me, not relevant or interesting)

---

## Circle/Circle Intersection

$$
\begin{aligned}
x_1^2 + y_1^2 &= r_1 \\
x_2^2 + y_2^2 &= r_2
\end{aligned}
$$

OBSERVE: Solving a polynomial of degree $n$ (in field $F$) can give results of form $a + b\sqrt[n]{c} : a,b,c \in F$

OBSERVE: This isn't in the original field! It forms a new field. We call it: a _field extension of degree $n$_.

---

## Field Extension FUN FACT

Extending a field twice in succession creates a new field extension with the degrees multiplied together. i.e. extending by degree 2 (square root) then by degree 3 (cube root) gives a degree of 6 for the combined field.

---

## 7-pointed star FUN FACT

X-coordinates are given by $2cos(2\pi k/7)$, which solves to numbers requiring cube roots, i.e. extension of degree 3.

---

### ▟▛ ▚▘ ▛▟ ▜▛ █▬█ █☰ ▟▛ █ ▟▛ 

* Using our three intersection primitives, we can only create field extensions of degree 2.
* By repeatedly doing this, we can create extensions with degrees of powers of 2 (since extending and already extended field, you multiply degrees together)
* Can't get to degree 3 using powers of 2.
* 7-pointed stars are impossible!

---

## Would you like to know more?

https://flags.xaviershay.com
https://blog.xaviershay.com/articles/fun-with-straightedge-and-compass.html