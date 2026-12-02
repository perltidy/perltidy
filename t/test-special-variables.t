# Test that the output does not depend on the special variables $/, $\ and
# $, set by the caller, for example with 'local $/;' to read a whole file:
# perltidy must use their default values.
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

my $source = <<'EOM';
#!/usr/bin/perl
# a comment
my $x=1;   # side comment

print "$x\n";
EOM

my $expect = <<'EOM';
#!/usr/bin/perl
# a comment
my $x = 1;    # side comment

print "$x\n";
EOM

my $dir  = tempdir( CLEANUP => 1 );
my $file = "$dir/output.pl";

# Run perltidy with output to a string, then to a file, and return both
sub run_perltidy {
    my ( $to_string, $stderr_string );
    Perl::Tidy::perltidy(
        argv        => '-npro -nmem',
        source      => \$source,
        destination => \$to_string,
        stderr      => \$stderr_string,
    );
    Perl::Tidy::perltidy(
        argv   => "-npro -nmem -o=$file",
        source => \$source,
        stderr => \$stderr_string,
    );
    open( my $fh, '<', $file ) or die "cannot read '$file': $!\n";
    binmode($fh);
    my $to_file = do { local $/ = undef; <$fh> };
    close($fh);
    return ( $to_string, $to_file );
}

my @cases = (
    [ '$/ = undef', sub { $/ = undef } ],
    [ '$/ = \4096', sub { $/ = \4096 } ],
    [ '$\ = "\n"',  sub { $\ = "\n" } ],
    [ '$, = q{,}',  sub { $, = q{,} } ],
);

plan tests => 3 * @cases;

foreach my $case (@cases) {
    my ( $name, $set ) = @{$case};
    my @warnings;
    my ( $to_string, $to_file );
    {
        local ( $/, $\, $, ) = ( $/, $\, $, );
        local $SIG{__WARN__} = sub { push @warnings, $_[0] };
        $set->();
        ( $to_string, $to_file ) = run_perltidy();
    }
    is( $to_string,  $expect, "$name: output to a string" );
    is( $to_file,    $expect, "$name: output to a file" );
    is( "@warnings", q{},     "$name: no warnings" );
}
