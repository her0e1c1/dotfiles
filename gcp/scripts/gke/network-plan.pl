use strict;
use warnings;
use JSON::PP;

my ($current, $previous) = @ARGV;
local $/;
my $cluster = decode_json(<STDIN>);
my $etag = $cluster->{etag} // die "The cluster has no etag\n";
my $networks = $cluster->{controlPlaneEndpointsConfig}{ipEndpointsConfig}{authorizedNetworksConfig} // {};

if (!$networks->{enabled}) {
  print "disabled\n";
  exit;
}

my @blocks = @{$networks->{cidrBlocks} // []};
my $add = (grep { $_->{cidrBlock} eq $current } @blocks) ? "" : $current;
my $remove = "";
if ($previous ne $current && grep { $_->{cidrBlock} eq $previous } @blocks) {
  $remove = $previous;
  @blocks = grep { $_->{cidrBlock} ne $previous } @blocks;
}
push @blocks, { cidrBlock => $add } if $add;

$networks->{cidrBlocks} = \@blocks;
my $update = {
  etag => $etag,
  desiredControlPlaneEndpointsConfig => {
    ipEndpointsConfig => { authorizedNetworksConfig => $networks },
  },
};
print "$add\n$remove\n", encode_json({ update => $update }), "\n";
