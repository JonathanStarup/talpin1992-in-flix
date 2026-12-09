pub mod Utils.StringCursor {
    use ToString.toString
    use Utils.StringCursor

    pub def mk(rc: Region[r], eof: Char, s: String): StringCursor[r] \ Write[r] =
        new StringCursor @ rc {p = 0, s = s, eof = eof}

    pub def peekChar(sc: StringCursor[r]): Char \ Read[r] =
        nthChar(0, sc)

    pub def nthChar(n: Int32, sc: StringCursor[r]): Char \ Read[r] = {
        if (inBounds(sc->p + n, sc)) String.charAt(sc->p + n, sc->s)
        else sc->eof
    }

    pub def remaining(sc: StringCursor[r]): String \ Read[r] = {
        if (inBounds(sc->p, sc)) String.slice(start = sc->p, end = String.length(sc->s), sc->s)
        else ""
    }

    pub def peek(n: Int32, sc: StringCursor[r]): String \ Read[r] = {
        let available = inBounds(sc->p + n - 1, sc);
        if (available) String.slice(start = sc->p, end = sc->p + n, sc->s)
        else String.slice(start = sc->p, end = String.length(sc->s), sc->s) + toString(sc->eof)
    }

    pub def take(n: Int32, sc: StringCursor[r]): String \ { Read[r], Write[r] } = {
        let res = peek(n, sc);
        sc->p = sc->p + n;
        res
    }

    pub def eat(s: String, sc: StringCursor[r]): Bool \ { Read[r], Write[r] } = {
        let len = String.length(s);
        if (peek(len, sc) == s) {
            discard take(len, sc);
            true
        } else {
            false
        }
    }

    pub def at(s: String, sc: StringCursor[r]): Bool \ Read[r] = {
        let len = String.length(s);
        if (peek(len, sc) == s) {
            true
        } else {
            false
        }
    }

    pub def dropWhile(f: Char -> Bool \ ef, sc: StringCursor[r]): Unit \ { ef, Read[r], Write[r] } = {
        let c = peekChar(sc);
        if (c != sc->eof and f(c)) {
            discard take(1, sc);
            dropWhile(f, sc)
        } else ()
    }

    pub def dropWhile!(f: Char -> Bool \ ef, sc: StringCursor[r]): Bool \ { ef, Read[r], Write[r] } = {
        let c = peekChar(sc);
        if (c != sc->eof and f(c)) {
            discard take(1, sc);
            dropWhile(f, sc);
            true
        } else false
    }

    pub def hasPrefix(s: String, sc: StringCursor[r]): Bool \ Read[r] = {
        peek(String.length(s), sc) == s
    }

    def inBounds(idx: Int32, sc: StringCursor[r]): Bool =
        idx < String.length(sc->s)

}
