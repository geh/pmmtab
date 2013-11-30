signature { propositions { k } }

theory
{
 <>[]false;
 []( ! <>[]false);
 [][](k  --> <>[]false);
 <><>k;
 []( (<>k) --> <>( (!k) & !<>[]false));
 [][]( (!<>[]false) --> <>( k & (<>[]false) & <>( k & [](k --> <>[]false) ) ) );
 [][]( (!<>[]false) --> []( (!<>[]false)
      --> <>(k & (<>[]false) & <>(
      (k & (!<>[]false) & <> ( k & (!<>[]false)  & <>(k &  (!<>[]false) &  [](k --> <>[]false )) ) )
      &
      <>(k &  (!<>[]false) &  [](k --> <>[]false ))
    ))));
}
