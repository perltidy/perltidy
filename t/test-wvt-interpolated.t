# Test that --warn-variable-types finds the constants and variables used in
# interpolated strings and here-docs, so that it does not report them as
# unused, with -wvt=c alone too.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
package P;
use constant
  { A => 0, B => 1, C => 2, D => 3, E => 4, F => 5, G => 6, Z => 7 };
my @x = ( [ 1, 2 ] );
my %h = ( a => { 3 => 4 } );
my $r = \@x;
print "$x[A] $r->[B] @{[ C ]} $h{a}{D} $x[0][E] ${\ G }\n";
print <<"EOT";
$x[F]
EOT

sub f {
    my ( $v1, @v2, @v3, $v4, $v5, $v6, $v7 );
    print "${ v1 } $#v2 $#{v3} $#$v4 $v5->[0]\n";
    s{$v7}{x};
    return;
}
EOS

my @cases = (
    [ 'c',   'Z' ],
    [ 'u',   '$v6' ],
    [ 'c u', 'Z $v6' ],
);

plan tests => scalar(@cases);

foreach my $case (@cases) {
    my ( $letters, $expect ) = @{$case};
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', "-wvt=$letters" ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );

    # Collect the names reported as unused
    my @names;
    foreach my $line ( split /\n/, $errorfile_string ) {
        if ( $line =~ /^\d+:c: use constant (\w+): appears unused/ ) {
            push @names, $1;
        }
        elsif ( $line =~ /^\d+:u: my (\S+)/ ) {
            push @names, $1;
        }
    }
    is( "@names", $expect, "-wvt='$letters': unused names" );
}
