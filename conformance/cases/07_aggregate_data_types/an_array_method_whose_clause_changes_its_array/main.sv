// A `with` clause may call a function that changes the array its method is
// walking, or what that array lies in: the array it is an element of, the
// tagged union it is a member of, or the object it is a property of. What the method then answers is unpredictable
// (LRM 7.12), so this case claims nothing of it; the run goes on and ends, and
// an array whose entries a clause removed holds what the clause left it. Each
// family of method is asked so, walking from the first entry and from the
// last, of a queue, a dynamic array and an associative array, by clauses that
// remove entries and by ones that add them.
module Top;
  class Holder;
    int q[$];
  endclass

  typedef union tagged {
    int qq[$][$];
    int n;
  } holder_u;

  typedef union tagged {
    int q[$];
    string s;
  } retagged_u;

  int q[$];
  int ql[$];
  int d[];
  int md[];
  int ds[];
  int a[int];
  int al[int];
  int g[int];
  int gq[$];
  int s[$];
  int dd[][$];
  int mq[$];
  int uq[$];
  int qq[$][$];
  int aq[int][$];
  Holder h;
  Holder hs;
  int qs[$][$];
  int ss[][4];
  holder_u u;
  retagged_u rt;
  retagged_u rs;
  int qp[$][$];
  bit pushed;
  int clause_runs;

  function automatic bit empties_q(int v);
    clause_runs = clause_runs + 1;
    q.delete();
    return v > 0;
  endfunction

  function automatic bit empties_ql(int v);
    clause_runs = clause_runs + 1;
    ql.delete();
    return v > 0;
  endfunction

  function automatic int empties_d(int v);
    clause_runs = clause_runs + 1;
    d = new[0];
    return v;
  endfunction

  function automatic int empties_md(int v);
    clause_runs = clause_runs + 1;
    md = new[0];
    return v + 1;
  endfunction

  function automatic int empties_ds(int v);
    clause_runs = clause_runs + 1;
    ds = new[0];
    return -v;
  endfunction

  function automatic bit takes_key(int key);
    clause_runs = clause_runs + 1;
    a.delete(key);
    return 1'b1;
  endfunction

  function automatic bit takes_al_key(int key);
    clause_runs = clause_runs + 1;
    al.delete(key);
    return 1'b0;
  endfunction

  function automatic int adds_key(int key);
    clause_runs = clause_runs + 1;
    g[key + 1] = 0;
    return 1;
  endfunction

  function automatic int grows_gq(int v);
    clause_runs = clause_runs + 1;
    gq.push_back(v);
    return v;
  endfunction

  function automatic int empties_s(int v);
    clause_runs = clause_runs + 1;
    s.delete();
    return -v;
  endfunction

  function automatic bit drops_outer(int v);
    clause_runs = clause_runs + 1;
    dd = new[0];
    return v > 0;
  endfunction

  function automatic int empties_mq(int v);
    clause_runs = clause_runs + 1;
    mq.delete();
    return v;
  endfunction

  function automatic int empties_uq(int v);
    clause_runs = clause_runs + 1;
    uq.delete();
    return v % 2;
  endfunction

  function automatic bit drops_qq(int v);
    clause_runs = clause_runs + 1;
    qq.delete();
    return v > 0;
  endfunction

  function automatic bit drops_aq(int v);
    clause_runs = clause_runs + 1;
    aq.delete();
    return v > 0;
  endfunction

  function automatic bit drops_h(int v);
    clause_runs = clause_runs + 1;
    h = null;
    return v > 0;
  endfunction

  function automatic int drops_qs(int v);
    clause_runs = clause_runs + 1;
    qs.delete();
    return -v;
  endfunction

  function automatic int drops_hs(int v);
    clause_runs = clause_runs + 1;
    hs = null;
    return -v;
  endfunction

  function automatic int drops_ss(int v);
    clause_runs = clause_runs + 1;
    ss = new[0];
    return -v;
  endfunction

  function automatic int drops_u(int v);
    clause_runs = clause_runs + 1;
    u.qq.delete();
    return -v;
  endfunction

  function automatic int pushes_qp(int v);
    clause_runs = clause_runs + 1;
    if (!pushed) qp.push_front('{9, 9, 9, 9});
    pushed = 1;
    return -v;
  endfunction

  function automatic bit retags_rt(int v);
    clause_runs = clause_runs + 1;
    rt = tagged s "retagged";
    return v > 0;
  endfunction

  function automatic int retags_rs(int v);
    clause_runs = clause_runs + 1;
    rs = tagged s "retagged";
    rs = tagged q '{7};
    return -v;
  endfunction

  int from_rt[$];
  int on_qs, on_hs, on_ss, on_u, on_qp, on_rt, on_rs;
  int least[$];
  int distinct[$];
  int from_qq[$];
  int from_aq[$];
  int from_h[$];
  int on_mq, on_uq, on_qq, on_aq, on_h;
  int found[$];
  int last[$];
  int folded;
  int mapped[];
  int keys[$];
  int last_keys[$];
  int added;
  int inner[$];
  int on_q, on_ql, on_d, on_md, on_ds, on_a, on_al, on_g, on_gq, on_s, on_dd;

  initial begin
    q = '{1, 2, 3, 4};
    clause_runs = 0;
    found = q.find with (empties_q(item));
    on_q = clause_runs;

    ql = '{1, 2, 3, 4};
    clause_runs = 0;
    last = ql.find_last with (empties_ql(item));
    on_ql = clause_runs;

    d = '{5, 6, 7};
    clause_runs = 0;
    folded = d.sum() with (empties_d(item));
    on_d = clause_runs;

    md = '{5, 6, 7};
    clause_runs = 0;
    mapped = md.map with (empties_md(item));
    on_md = clause_runs;

    ds = '{3, 1, 2};
    clause_runs = 0;
    ds.sort() with (empties_ds(item));
    on_ds = clause_runs;

    a[10] = 1;
    a[20] = 2;
    a[30] = 3;
    clause_runs = 0;
    keys = a.find_index with (takes_key(item.index));
    on_a = clause_runs;

    al[10] = 1;
    al[20] = 2;
    al[30] = 3;
    clause_runs = 0;
    last_keys = al.find_last_index with (takes_al_key(item.index));
    on_al = clause_runs;

    g[0] = 0;
    clause_runs = 0;
    added = g.sum() with (adds_key(item.index));
    on_g = clause_runs;

    gq = '{3, 1, 2};
    clause_runs = 0;
    gq.sort() with (grows_gq(item));
    on_gq = clause_runs;

    s = '{3, 1, 2};
    clause_runs = 0;
    s.sort() with (empties_s(item));
    on_s = clause_runs;

    dd = new[1];
    dd[0] = '{1, 2, 3};
    clause_runs = 0;
    inner = dd[0].find with (drops_outer(item));
    on_dd = clause_runs;

    mq = '{4, 2, 6};
    clause_runs = 0;
    least = mq.min with (empties_mq(item));
    on_mq = clause_runs;

    uq = '{1, 2, 3, 4};
    clause_runs = 0;
    distinct = uq.unique with (empties_uq(item));
    on_uq = clause_runs;

    qq.push_back('{1, 2, 3});
    clause_runs = 0;
    from_qq = qq[0].find with (drops_qq(item));
    on_qq = clause_runs;

    aq[1] = '{1, 2, 3};
    clause_runs = 0;
    from_aq = aq[1].find with (drops_aq(item));
    on_aq = clause_runs;

    h = new;
    h.q = '{1, 2, 3};
    clause_runs = 0;
    from_h = h.q.find with (drops_h(item));
    on_h = clause_runs;

    qs.push_back('{3, 1, 2});
    clause_runs = 0;
    qs[0].sort() with (drops_qs(item));
    on_qs = clause_runs;

    hs = new;
    hs.q = '{3, 1, 2};
    clause_runs = 0;
    hs.q.sort() with (drops_hs(item));
    on_hs = clause_runs;

    ss = new[1];
    ss[0] = '{4, 3, 2, 1};
    clause_runs = 0;
    ss[0][1:2].sort() with (drops_ss(item));
    on_ss = clause_runs;

    u = tagged qq '{'{3, 1, 2}};
    clause_runs = 0;
    u.qq[0].sort() with (drops_u(item));
    on_u = clause_runs;

    qp.push_back('{4, 3, 2, 1});
    pushed = 0;
    clause_runs = 0;
    qp[0][1:2].sort() with (pushes_qp(item));
    on_qp = clause_runs;

    rt = tagged q '{1, 2, 3};
    clause_runs = 0;
    from_rt = rt.q.find with (retags_rt(item));
    on_rt = clause_runs;

    rs = tagged q '{3, 1, 2};
    clause_runs = 0;
    rs.q.sort() with (retags_rs(item));
    on_rs = clause_runs;
  end

  final begin
    if (q.size() !== 0 || ql.size() !== 0 || s.size() !== 0)
      $fatal(1, "queues their clauses emptied held %0d, %0d and %0d elements",
             q.size(), ql.size(), s.size());
    if (d.size() !== 0 || md.size() !== 0 || ds.size() !== 0)
      $fatal(1, "dynamic arrays their clauses emptied held %0d, %0d and %0d elements",
             d.size(), md.size(), ds.size());
    if (a.num() !== 0 || al.num() !== 0)
      $fatal(1, "associative arrays whose clauses took every key held %0d and %0d",
             a.num(), al.num());
    if (g.num() < 2)
      $fatal(1, "an associative array a clause added to held %0d entries", g.num());
    if (gq.size() <= 3)
      $fatal(1, "a queue a sort clause grew held %0d elements", gq.size());
    if (dd.size() !== 0 || qq.size() !== 0 || aq.num() !== 0)
      $fatal(1, "arrays whose element a clause walked held %0d, %0d and %0d entries",
             dd.size(), qq.size(), aq.num());
    if (mq.size() !== 0 || uq.size() !== 0)
      $fatal(1, "queues a min and a unique clause emptied held %0d and %0d elements",
             mq.size(), uq.size());
    if (rt.s != "retagged")
      $fatal(1, "a union a find clause retagged held \"%s\"", rt.s);
    if (h !== null || hs !== null)
      $fatal(1, "a handle a clause dropped was not null");
    if (qp.size() !== 2 || qp[0].size() !== 4 || qp[0][0] !== 9 || qp[0][1] !== 9 ||
        qp[0][2] !== 9 || qp[0][3] !== 9)
      $fatal(1, "an element a clause put ahead of the one being sorted was changed");
    if (qs.size() !== 0 || ss.size() !== 0)
      $fatal(1, "arrays whose element a sort clause walked held %0d and %0d entries",
             qs.size(), ss.size());
    if (on_q < 1 || on_ql < 1 || on_d < 1 || on_md < 1 || on_ds < 1 || on_a < 1 ||
        on_al < 1 || on_g < 1 || on_gq < 1 || on_s < 1 || on_dd < 1 || on_mq < 1 ||
        on_uq < 1 || on_qq < 1 || on_aq < 1 || on_h < 1 || on_qs < 1 || on_hs < 1 ||
        on_ss < 1 || on_u < 1 || on_qp < 1 || on_rt < 1 || on_rs < 1)
      $fatal(1, "a clause ran no time");
    $display("All checks passed");
  end
endmodule
